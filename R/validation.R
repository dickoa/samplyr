#' Validate a frame against a design
#'
#' @description
#' Checks if a data frame contains all required variables for a sampling
#' design and reports any issues.
#'
#' It is one of five checks that run before anything is drawn, each for
#' its own question:
#'
#' | Function | Question it answers |
#' |---|---|
#' | `validate_frame()` | Would [execute()] accept this frame for this design? |
#' | [frame_summary()] | Which pools, takes and chances does the design resolve on the frame? |
#' | [exante_expectation()] | What chance, or expected number of hits, does each unit of a register have? |
#' | [compare_designs()] | Do two designs give the same allocation or the same chances on one frame? |
#' | [variance_estimators()] | Which variance estimators can the design's sample be exported to? |
#'
#' @param design A `sampling_design` object, or a `tbl_sample`. A fully
#'   executed sample validates its stored design and compares its frame
#'   digest (when present) against `frame`. A partial sample validates
#'   the frame that would continue it, against the units it selected.
#' @param frame A data frame to validate, or an ordered list of stage
#'   frames: one per stage, in the order [execute()] would receive them.
#'   Each entry may itself be hierarchical. A data frame and a
#'   one-element list are the same input, as they are in [execute()],
#'   and every check here is one [execute()] runs before it samples: a
#'   frame this accepts is a frame execution accepts.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages Which stage(s) to validate against. Defaults to all
#'   stages, and for a partial `tbl_sample` to every remaining stage,
#'   matching [execute()]. Where one frame cannot say whether it is the
#'   next stage's register or a hierarchy covering the rest, `stages` is
#'   required, again as in [execute()].
#' @param fingerprint How to report differences between `frame` and
#'   what was recorded earlier: the frame fingerprint stored in a
#'   design file (designs restored with [read_design()] when saved
#'   with `frame =`) and the frame digest recorded at execution (when
#'   `design` is a `tbl_sample`, or a restored design whose receipt
#'   carries one). One of `"inform"` (default, emits a message),
#'   `"warn"`, or `"ignore"`. Both comparisons are informational and
#'   never fail validation, because a design remains executable on any
#'   frame that passes the variable checks.
#'
#' @return Invisibly returns `TRUE` if validation passes.
#'   Throws an informative error if validation fails.
#'
#' @details
#' Validation checks include:
#' - Presence of required stratification variables
#' - Presence of required clustering variables
#' - Presence of measure of size (MOS) variables for PPS sampling
#' - Non-empty frame
#' - Finite, non-negative values for MOS variables
#' - In every candidate pool of a stage drawn by size, after any certainty
#'   selection, a positive total measure of size, and for a draw without
#'   replacement other than `pps_poisson`, whose probabilities sum to the take,
#'   at least as many units of positive size as the take
#' - At a stage with a `reserve`, a take of at least 2 in every candidate
#'   pool that holds more units than its take, whether the take comes from
#'   `n`, `frac` or an allocation
#'
#' A fixed-size stage drawn without replacement whose take exceeds the
#' population of a candidate pool is not an error by default, because
#' [execute()] takes every unit of that pool and warns. A stage that sets
#' `on_capped = "error"` in [draw()] is refused here, as [execute()] refuses it.
#' Otherwise `validate_frame()` names such pools in a message of class
#' `samplyr_message_capped_pools`, with the `stage` and a `payload` holding
#' `pool_keys`, `n_capped` and `n_pools`. A candidate pool is one the stage
#' would draw from if its parent were selected, so the message does not depend
#' on the seed. The labels are the `pool_key` column of `frame_summary(design,
#' frame, detail = "pool")`.
#'
#' In the same way, a candidate parent that lacks a stratum an explicit `n`
#' names is reported with `samplyr_message_absent_strata`, the message
#' [execute()] raises for a selected parent (see [execution_conditions]).
#'
#' For designs restored with [read_design()], if the design file carries a
#' frame fingerprint, `validate_frame()` also compares it against `frame`
#' and reports what changed (rows, columns, column types, or content).
#'
#' When a frame digest is available (an executed `tbl_sample`, or a
#' design file written from one), the structural comparison goes
#' further: the role-scoped fingerprint (analysis columns added later
#' do not trigger it), the frame size, and per-pool population sizes
#' recomputed from `frame` at every stage the digest can anchor
#' (stage 1 over the universe and later stages under the recorded
#' parents). The report says where the frame drifted, not merely that
#' it did.
#'
#' # Ordered stage frames
#'
#' A data frame means one hierarchy. A list means separately supplied
#' stage frames, and `validate_frame()` then checks everything
#' [execute()] checks before it draws: the frame count, the columns
#' each stage selects on, cluster-level variables that must be constant
#' within a unit, ancestry types that must be joinable, and ancestry
#' values that name no parent.
#'
#' Values are judged on every unit a stage could reach, not on the parents a
#' draw happens to select. Missing, `NA` or mistyped strata, clusters,
#' measures of size and the other columns a stage reads are refused.
#' [execute()] runs the
#' same check on every later stage before it draws, so whether a frame is
#' accepted never depends on the seed. Both also refuse a size in `n` or `frac`
#' for a stratum no reachable unit belongs to, which would otherwise be dropped
#' without a word. Tables that only describe strata, such as `variance`, may
#' hold extra rows, and so may a take table keyed by a parent's identifier, for
#' the parents a continuation did not select.
#'
#' It also checks candidate coverage, and is stricter there than
#' execution: a unit reachable at one stage with no rows in the
#' register the next stage samples from is refused. [execute()] only warns,
#' because the sample it happens to draw may never need that unit. The
#' two agree on realized parents, which fail in both.
#'
#' # Continuing a partial sample
#'
#' When `design` is a `tbl_sample` with stages left to run,
#' `validate_frame()` checks the supplied frames against the units that
#' sample actually selected, through the same transition the
#' continuation would use: complete ancestry, joinable key types, no
#' missing parent identifiers, and a row for every selected parent. It
#' accepts the same shapes [execute()] does, so one register per
#' remaining stage works here as it does there. The recorded fingerprint
#' and frame digest are not compared, because they describe the frame
#' the executed stages drew from rather than the register the next stage
#' needs.
#'
#' # Preparing a second phase
#'
#' When `frame` is itself a `tbl_sample` (that is, the design is being
#' prepared as phase 2 of a two-phase sample), `validate_frame()` also
#' pre-flights the two-phase export requirements. It warns when the
#' phase-1 sample was modified after execution, since both exports then
#' refuse the second phase. Rows drawn from the phase-1 sample link to it
#' by position, so they need no identifier. When a later stage of phase 2
#' draws from a register of its own, the link is the compound of every
#' identifier either phase declares with [cluster_by()] that both samples
#' carry, which is the bridge [as_svydesign()] builds, and it warns when
#' neither phase declares an identifier the phase-1 sample carries and when
#' the identifiers together do not uniquely identify phase-1 rows. Problems
#' are reported as warnings rather than errors, because selection and
#' weighting work without linkage. Only the export needs it.
#'
#' A previous-phase sample also carries identifiers that later stages
#' must keep. One that varies inside a sampling unit cannot be carried,
#' and is refused here for the same reason [execute()] refuses it: a
#' clustered stage keeps one representative row, so by the time anything
#' downstream looks, the disagreement is gone.
#'
#' @examples
#' # A design stratified by region, with PPS on household counts
#' design <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 10, method = "pps_brewer", mos = households)
#'
#' # Validate against bfa_eas (should pass)
#' validate_frame(design, bfa_eas)
#'
#' # Create a frame missing required variables (will fail)
#' bad_frame <- data.frame(id = 1:100, value = rnorm(100))
#' try(validate_frame(design, bad_frame))
#'
#' # Validate only specific stages of a multi-stage design
#' zwe_frame <- zwe_eas |>
#'   dplyr::mutate(district_hh = sum(households), .by = district)
#'
#' multi_design <- sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 20, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 10)
#'
#' # Validate stage 1 only
#' validate_frame(multi_design, zwe_frame, stages = 1)
#'
#' # One register per stage: a list, in the order execute() receives them
#' districts <- zwe_frame |>
#'   dplyr::distinct(district, district_hh)
#' validate_frame(multi_design, list(districts, zwe_eas))
#'
#' # A partial sample validates the register that would continue it
#' stage1 <- execute(multi_design, districts, stages = 1, seed = 5)
#' validate_frame(stage1, zwe_eas)
#'
#' # Designs restored from a file also check the stored frame fingerprint
#' path <- tempfile(fileext = ".json")
#' write_design(design, path, frame = bfa_eas)
#' restored <- read_design(path)
#'
#' # Same frame, no message
#' validate_frame(restored, bfa_eas)
#'
#' # A modified frame passes validation with an informational message
#' validate_frame(restored, bfa_eas[-1, ])
#' unlink(path)
#'
#' @family execution
#' @export
validate_frame <- function(
  design,
  frame,
  ...,
  stages = NULL,
  fingerprint = c("inform", "warn", "ignore")
) {
  check_keyword_args(enquos(...), c("stages", "fingerprint"))
  fingerprint <- with_error_class(
    rlang::arg_match(fingerprint),
    "samplyr_error_validate_argument"
  )

  digest <- NULL
  partial_sample <- NULL
  # Preserve whether the caller supplied an executed sample.
  continuing <- is_tbl_sample(design)
  if (is_tbl_sample(design)) {
    digest <- get_frame_digest(design)
    if (!is_null(digest) && identical(digest$status, "invalidated")) {
      digest <- NULL
    }
    # Retain the sample only for next-stage frame validation.
    if (length(remaining_stages(design)) > 0) {
      partial_sample <- design
    }
    design <- get_design(design)
  } else if (is_sampling_design(design)) {
    digest <- attr(design, "execution")$frame_digest
  }
  if (!is_sampling_design(design)) {
    abort_samplyr(
      "{.arg design} must be a {.cls sampling_design} or a
       {.cls tbl_sample}",
      class = "samplyr_error_design_expected"
    )
  }

  # Normalize frames exactly as `execute()` does.
  supplied <- normalize_frame_input(frame)
  check_frames_executable(
    supplied$frames,
    labels = supplied$labels,
    allow_generated = continuing,
    allow_stripped = continuing
  )

  validate_frame_registers(
    design,
    supplied$frames,
    stages,
    fingerprint,
    partial_sample,
    digest = digest
  )
}

#' Stages of a sample's design that it has not executed
#' @noRd
remaining_stages <- function(sample) {
  setdiff(
    seq_along(get_design(sample)$stages),
    get_stages_executed(sample)
  )
}

#' Walk the candidate population through every stage transition
#'
#' The deterministic counterpart of an execution. Every candidate is treated as
#' selected, so each register is linked and carried exactly as it would be, and
#' what a stage will actually see is available to validate. Without this,
#' validation judges raw registers and contradicts execution in both
#' directions: it rejects a register that legitimately omits a carried stratum,
#' and accepts one whose copy of that stratum disagrees.
#'
#' @param previous_sample The realized sample a continuation extends, or `NULL`
#'   for a design start, where the first register is the population.
#' @param tolerate_gaps Link a candidate parent with no rows in the next
#'   register to nothing instead of refusing it. `execute()` tolerates such a
#'   gap until a unit it selects falls in one.
#' @param check A function of the entry index and its effective frame, run on
#'   each frame before the next one is linked to it, or `NULL`. A defect in a
#'   stage's frame is then reported as itself, not as the linkage failure it
#'   would cause at the stage below.
#' @return One effective frame per scheduled entry.
#' @noRd
effective_register_frames <- function(
  schedule,
  design,
  previous_sample = NULL,
  phase_link_vars = character(0),
  tolerate_gaps = FALSE,
  check = NULL,
  prn_record = NULL,
  call = caller_env()
) {
  entries <- schedule$entries
  effective <- vector("list", length(entries))
  parent <- previous_sample
  record <- prn_record
  reach <- prn_walk_unreachable(design)

  for (i in seq_along(entries)) {
    entry <- entries[[i]]
    effective[[i]] <- if (is_null(parent)) {
      entry$frame
    } else {
      link_stage_frame(
        entry$frame,
        parent,
        design,
        entry$stage,
        frame_index = entry$frame_index,
        frame_label = entry$frame_label,
        phase_link_vars = phase_link_vars,
        check_coverage = !tolerate_gaps,
        parent_drawn = !is_null(previous_sample) && i == 1L,
        call = call
      )$frame
    }
    reach$add(entry$stage, effective[[i]])
    check_stage_prn_record(
      effective[[i]],
      record,
      design,
      entry$stage,
      unreachable = function() reach$at(i),
      call = call
    )
    record <- add_prn_record(
      record,
      prn_record_entry(design, entry$stage, effective[[i]])
    )
    if (!is_null(check)) {
      check(i, effective[[i]])
    }
    parent <- effective[[i]]
  }
  effective
}

#' Validate an ordered list of stage frames without drawing a sample
#'
#' Explicit validation is strict where execution is permissive: a candidate
#' parent no later register can serve is a defect here, while `execute()` only
#' warns because the realization it draws may never need that parent. Every
#' other check is the one execution runs, called on the same primitives so the
#' two cannot drift.
#' @noRd
validate_frame_registers <- function(
  design,
  frames,
  stages,
  fingerprint,
  partial_sample = NULL,
  digest = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  executed <- if (is_null(partial_sample)) {
    NULL
  } else {
    get_stages_executed(partial_sample)
  }
  previous_sample <- if (is_null(partial_sample)) {
    NULL
  } else {
    as.data.frame(partial_sample)
  }

  # Run all static execution preflight checks.
  schedule <- stage_frame_schedule(
    design,
    frames,
    stages,
    executed = executed,
    draws = FALSE,
    call = call
  )
  check_reserve_order(design, schedule$stages, partial_sample, call = call)
  design <- resolve_cluster_nesting(design, schedule$entries, previous_sample)

  # Compare drift only for frames already used by executed stages.
  if (is_null(partial_sample)) {
    check_frame_fingerprint(design, frames, fingerprint)
    check_digest_drift(digest, design, frames[[1]], fingerprint)
  }

  # Only a design start may receive a previous-phase sample.
  prev_phase <- NULL
  if (is_null(partial_sample)) {
    prepared <- prepare_multiphase_frame(schedule$entries[[1]]$frame)
    prev_phase <- prepared$prev_phase
    if (!is_null(prev_phase)) {
      for (i in seq_along(schedule$entries)) {
        if (schedule$entries[[i]]$frame_index == 1L) {
          schedule$entries[[i]]$frame <- prepared$frame
        }
      }
    }
  } else {
    prev_phase <- sample_prev_phase(partial_sample)
  }
  phase_link_vars <- phase_link_vars_of(prev_phase)
  check_phase_key_invariance(schedule, design, phase_link_vars, prev_phase)
  # Inspect phase identifiers before preparation strips generated columns.
  # Rows drawn from the phase-1 sample alone link by their position.
  from_phase1 <- vapply(
    schedule$entries,
    function(e) {
      identical(as.integer(e$frame_index), 1L)
    },
    logical(1)
  )
  if (!all(from_phase1)) {
    check_phase_linkage(design, frames[[1]])
  }
  if (
    is_null(partial_sample) &&
      is_tbl_sample(frames[[1]]) &&
      !sample_realization_status(frames[[1]])$ok
  ) {
    warn_samplyr(
      c(
        "The phase-1 sample was modified after execution.",
        "i" = "A second phase drawn from it is selected, but
             {.fn as_svydesign} and {.fn as_svrepdesign} refuse it, except
             random groups of replicates."
      ),
      class = "samplyr_warning_modified_sample"
    )
  }

  # Check supplied-register ancestry before linkage filters rows.
  frame_of_stage <- vapply(
    schedule$entries,
    function(e) as.integer(e$frame_index),
    integer(1)
  )
  names(frame_of_stage) <- vapply(schedule$entries, `[[`, numeric(1), "stage")
  for (entry in schedule$entries) {
    # On a frame the stage above reads, a missing id is that stage's defect.
    above <- unname(frame_of_stage[as.character(entry$stage - 1L)])
    if (identical(above, as.integer(entry$frame_index))) {
      issues <- frame_var_na_issues(
        design$stages[[entry$stage - 1L]],
        entry$frame,
        entry$stage - 1L
      )
      if (length(issues) > 0L) {
        report_validation_issues(issues)
      }
    }
    parent_vars <- collect_ancestor_cluster_vars(design, entry$stage)
    check_parent_key_na(
      entry$frame,
      intersect(parent_vars, names(entry$frame)),
      design,
      entry$stage,
      entry$frame_index,
      entry$frame_label,
      call = call
    )
  }
  check_register_key_types(design, schedule, call = call)
  abort_incomplete_registers(
    schedule,
    design,
    previous_sample = previous_sample,
    call = call
  )
  # A certainty plan holds for the register it was solved on, as execute()
  # checks.
  validate_certainty_bridge(design, schedule, call = call)

  # Judge each stage on its effective linked frame.
  effective <- effective_register_frames(
    schedule,
    design,
    previous_sample,
    phase_link_vars,
    prn_record = c(
      phase_prn_record(prev_phase$sample, design, schedule$stages, call),
      continued_prn_record(partial_sample, design, schedule$stages, call)
    ),
    check = function(i, frame) {
      if (i == 1L && !is_null(previous_sample)) {
        check_register_draws(
          frame,
          previous_sample,
          design,
          schedule$entries[[i]]$stage,
          call = call
        )
      }
      check_clusters_within_strata(
        design,
        schedule$entries[[i]],
        frame,
        call = call
      )
      check_register_cluster_invariants(
        design,
        schedule$entries[[i]],
        frame,
        call = call
      )
    },
    call = call
  )

  issues <- list()
  for (i in seq_along(schedule$entries)) {
    stage_idx <- schedule$entries[[i]]$stage
    issues <- c(
      issues,
      frame_var_issues(
        design$stages[[stage_idx]],
        effective[[i]],
        stage_idx
      )
    )
  }
  if (length(issues) > 0) {
    report_validation_issues(issues)
  }
  check_schedule_strata_known(
    schedule,
    effective,
    design,
    selected = partial_sample,
    call = call
  )
  inform_unselected_rows(schedule, effective, partial_sample)

  for (i in seq_along(schedule$entries)) {
    stage_idx <- schedule$entries[[i]]$stage
    check_variance_strata(design, stage_idx, effective[[i]], call = call)
    targets <- check_stage_targets(design, stage_idx, effective[[i]])
    refuse_reserve_take(stage_idx, targets$thin_reserve, call = call)
    refuse_mos_pools(stage_idx, targets, call = call)
    refuse_certainty_overflow(stage_idx, targets$overflow, call = call)
    refuse_capped_stage(design, stage_idx, targets$capped, call = call)
    inform_allocation(stage_idx, targets$allocation)
    inform_capped_pools(stage_idx, targets$capped)
    if (targets$absent$n_absent > 0L) {
      inform_absent_strata(stage_idx, targets$absent, candidate = TRUE)
    }
  }

  invisible(TRUE)
}

#' Whether a stage takes one constant number of rows from each parent
#'
#' Such a stage has one pool per parent, so `check_stage_targets()` compares
#' the take with each parent's row count instead of resolving each pool.
#' @noRd
is_constant_take <- function(spec, by_size) {
  draw <- spec$draw_spec
  n <- draw$n
  is.numeric(n) &&
    length(n) == 1L &&
    !is.data.frame(n) &&
    is_null(draw$frac) &&
    length(spec$strata$vars) == 0L &&
    is_null(spec$clusters) &&
    !by_size &&
    is_null(draw$reserve) &&
    is_null(draw$cohort_takes) &&
    is_null(draw$certainty_size) &&
    is_null(draw$certainty_prop)
}

#' Check every candidate pool's take without simulating a selection
#'
#' Rejects deterministic exclusions. Returns the pools whose fixed take
#' without replacement exceeds their population (`capped`), the pools drawn
#' by size with no positive measure of size (`zero_mos`) or with fewer units
#' of positive size than a take their probabilities must sum to
#' (`short_mos`), and
#' the strata an explicit `n` names that a parent lacks (`absent`), all named
#' as execution names them. Under an allocation method, `allocation` holds the
#' sizes it gave in each parent.
#' @noRd
check_stage_targets <- function(design, stage_idx, frame) {
  rlang::local_error_call(caller_env())
  short <- list(pool_keys = character(0), n_capped = 0L, n_pools = 0L)
  absent <- list(pool_keys = character(0), n_absent = 0L)
  zero_mos <- list(pool_keys = character(0), n_pools = 0L, n_found = 0L)
  short_mos <- zero_mos
  thin_reserve <- zero_mos
  overflow <- zero_mos
  spec <- design$stages[[stage_idx]]
  draw <- spec$draw_spec
  strict_certainty <- identical(draw$certainty_overflow, "error")
  allocation <- list(
    alloc = spec$strata$alloc,
    n = draw$n,
    n_parents = 0L,
    n_tied = 0L,
    pool_keys = character(0),
    sizes = numeric(0)
  )
  out <- function() {
    list(
      capped = short,
      zero_mos = zero_mos,
      short_mos = short_mos,
      thin_reserve = thin_reserve,
      overflow = overflow,
      absent = absent,
      allocation = allocation
    )
  }
  if (is_null(draw) || nrow(frame) == 0L) {
    return(out())
  }
  # Stored certainty plans are validated by the planning bridge.
  if (!is_null(draw$certainty_plan)) {
    return(out())
  }
  ancestors <- collect_ancestor_cluster_vars(design, stage_idx)
  fixed_take <- !is_null(draw$n) &&
    !is_random_size_method(draw) &&
    !is_multi_hit_method(draw)
  route <- mos_route(draw)
  by_size <- !is.na(route)
  pool_record <- function(record, units, groups, which, strata) {
    first <- vapply(groups[which], function(g) g[[1]], integer(1))
    labels <- exante_pool_labels(
      design,
      stage_idx,
      units,
      first,
      strata,
      ancestors
    )
    record$pool_keys <- c(record$pool_keys, labels[!is.na(labels)])
    record$n_found <- record$n_found + length(which)
    record
  }
  parents <- if (length(ancestors)) {
    split_row_indices(frame, ancestors)$indices
  } else {
    list(seq_len(nrow(frame)))
  }
  if (is_constant_take(spec, by_size)) {
    if (!fixed_take) {
      return(out())
    }
    over <- which(draw$n > lengths(parents))
    short$n_pools <- length(parents)
    short$n_capped <- length(over)
    for (rows in parents[over]) {
      labels <- exante_pool_labels(
        design,
        stage_idx,
        frame[rows, , drop = FALSE],
        1L,
        spec$strata$vars,
        ancestors
      )
      short$pool_keys <- c(short$pool_keys, labels[!is.na(labels)])
    }
    return(out())
  }
  read_parent <- parent_table_reader(
    spec$draw_spec,
    spec$strata,
    frame,
    ancestors
  )
  here <- current_env()
  pool_certainty <- function(mos, size, pool_draw, units, first, strata) {
    rlang::local_error_call(here)
    withCallingHandlers(
      identify_certainty(
        mos,
        size,
        pool_draw$certainty_size,
        pool_draw$certainty_prop,
        take_all = pool_takes_all(pool_draw)
      ),
      samplyr_error_certainty_zero_probability = function(e) {
        stop_in_pool(
          e,
          stage_idx,
          exante_pool_labels(design, stage_idx, units, first, strata, ancestors)
        )
      }
    )
  }
  for (rows in parents) {
    units <- frame[rows, , drop = FALSE]
    if (!is_null(spec$clusters)) {
      units <- units[!duplicated(units[spec$clusters$vars]), , drop = FALSE]
    }
    # The rows of the stage's tables that can name this parent.
    tables <- read_parent(units)
    draw <- tables$draw
    spec$strata <- tables$strata
    strata <- spec$strata$vars
    groups <- if (length(strata)) {
      split_row_indices(units, strata)$indices
    } else {
      list(seq_len(nrow(units)))
    }
    # A cohort sizes its take on the whole listing, as the draw does.
    parent_draw <- resolve_parent_draw_spec(draw, units)
    sizes <- if (length(strata)) {
      info <- calculate_stratum_sizes(
        stratum_info_from_groups(units, strata, groups),
        spec$strata,
        parent_draw
      )
      info$.n_h
    } else {
      parent_draw$n %||%
        frac_pool_size(nrow(units), parent_draw$frac, parent_draw)
    }
    if (!is_null(spec$strata$alloc) && length(strata)) {
      allocation$n_parents <- allocation$n_parents + 1L
      allocation$n_tied <- allocation$n_tied + any(attr(info, "tied") %in% TRUE)
      allocation$sizes <- c(allocation$sizes, sizes)
      allocation$pool_keys <- c(
        allocation$pool_keys,
        key_labels(info, strata_label_vars(spec$strata))
      )
    }
    # A rate or an allocation can give a reserve pool a take below 2.
    if (!is_null(draw$reserve)) {
      thin <- which(sizes < 2 & lengths(groups) > sizes)
      thin_reserve$n_pools <- thin_reserve$n_pools + length(groups)
      if (length(thin)) {
        thin_reserve <- pool_record(thin_reserve, units, groups, thin, strata)
      }
    }
    if (fixed_take || !is_null(draw$cohort_takes)) {
      over <- which(sizes > lengths(groups))
      # An allocated total above the population exhausts every stratum.
      if (
        !is_null(spec$strata$alloc) &&
          !is.data.frame(draw$n) &&
          length(draw$n) == 1L &&
          draw$n > sum(lengths(groups))
      ) {
        over <- seq_along(groups)
      }
      short$n_pools <- short$n_pools + length(groups)
      short$n_capped <- short$n_capped + length(over)
      # Labels cost a lookup per parent, so only short pools get them.
      if (length(over)) {
        first <- vapply(groups[over], function(g) g[[1]], integer(1))
        labels <- exante_pool_labels(
          design,
          stage_idx,
          units,
          first,
          strata,
          ancestors
        )
        short$pool_keys <- c(short$pool_keys, labels[!is.na(labels)])
      }
    }
    if (length(ancestors) > 0L && length(strata) > 0L) {
      missing <- absent_named_strata(
        units,
        strata,
        setdiff(
          strata,
          c(ancestors, collect_ancestor_strata_vars(design, stage_idx))
        ),
        draw$n
      )
      if (length(missing) > 0L) {
        parent <- path_labels(
          units[1, ancestors, drop = FALSE],
          ancestors,
          ancestor_cluster_levels(design, stage_idx)
        )
        absent$pool_keys <- c(
          absent$pool_keys,
          paste(parent, missing, sep = " > ")
        )
        absent$n_absent <- absent$n_absent + length(missing)
      }
    }
    has_certainty <- !is_null(draw$certainty_size) ||
      !is_null(draw$certainty_prop)
    if (has_certainty) {
      overflow$n_pools <- overflow$n_pools + length(groups)
    }
    if (by_size) {
      findings <- rep(NA_character_, length(groups))
      lookup <- if (has_certainty) {
        prepare_stratum_draw_lookup(draw, strata, units)
      }
      whole <- take_all_rows(units, strata, draw)
      for (j in seq_along(groups)) {
        if (whole[groups[[j]][[1]]]) {
          next
        }
        mos_vals <- units[[draw$mos]][groups[[j]]]
        take <- min(sizes[j], length(mos_vals))
        if (has_certainty && sum(mos_vals) > 0) {
          pool <- units[groups[[j]], , drop = FALSE]
          pool_draw <- if (length(strata)) {
            resolve_stratum_draw_spec(
              draw,
              pool[1, strata, drop = FALSE],
              strata,
              make_group_key(pool[1, strata, drop = FALSE], strata),
              lookup
            )
          } else {
            draw
          }
          cert <- pool_certainty(
            mos_vals,
            sizes[j],
            pool_draw,
            units,
            groups[[j]][[1]],
            strata
          )
          if (strict_certainty && cert$n_remaining < 0) {
            overflow <- pool_record(overflow, units, groups, j, strata)
          }
          mos_vals <- mos_vals[cert$remaining_idx]
          take <- min(max(cert$n_remaining, 0), length(mos_vals))
        }
        # The take sondage spreads over the pool, after any certainty.
        findings[j] <- mos_shortfall(mos_vals, take, route)
      }
      zero_mos$n_pools <- zero_mos$n_pools + length(groups)
      short_mos$n_pools <- short_mos$n_pools + length(groups)
      zero <- which(findings %in% "zero")
      few <- which(findings %in% "short")
      if (length(zero)) {
        zero_mos <- pool_record(zero_mos, units, groups, zero, strata)
      }
      if (length(few)) {
        short_mos <- pool_record(short_mos, units, groups, few, strata)
      }
      next
    }
    if (!has_certainty) {
      next
    }
    lookup <- prepare_stratum_draw_lookup(draw, strata, units)
    for (j in seq_along(groups)) {
      pool <- units[groups[[j]], , drop = FALSE]
      pool_draw <- if (length(strata)) {
        resolve_stratum_draw_spec(
          draw,
          pool[1, strata, drop = FALSE],
          strata,
          make_group_key(pool[1, strata, drop = FALSE], strata),
          lookup
        )
      } else {
        draw
      }
      cert <- pool_certainty(
        pool[[draw$mos]],
        sizes[j],
        pool_draw,
        units,
        groups[[j]][[1]],
        strata
      )
      if (strict_certainty && cert$n_remaining < 0) {
        overflow <- pool_record(overflow, units, groups, j, strata)
      }
    }
  }
  out()
}

#' State the sizes an allocation method gave a stage
#'
#' The scope of `n` is the most common misreading of a stratified design,
#' and the split is the evidence for it. Information, not a warning, since
#' the split cannot tell which reading was meant.
#' @noRd
inform_allocation <- function(stage_idx, x) {
  if (is_null(x$alloc) || x$n_parents == 0L) {
    return(invisible(NULL))
  }
  alloc_text <- paste0("alloc = \"", x$alloc, "\"")
  n_text <- if (is.numeric(x$n) && length(x$n) == 1L) {
    paste("n =", format(x$n))
  } else {
    "n"
  }
  if (x$n_parents == 1L) {
    shown <- min(length(x$sizes), 8L)
    takes <- paste(
      paste0(
        "\"",
        x$pool_keys[seq_len(shown)],
        "\" = ",
        x$sizes[seq_len(shown)]
      ),
      collapse = ", "
    )
    if (length(x$sizes) > shown) {
      takes <- paste0(takes, ", and ", length(x$sizes) - shown, " more")
    }
    header <- "Stage {stage_idx}: {.code {alloc_text}} shares
               {.code {n_text}} across {length(x$sizes)} strat{?um/a}."
    detail <- c("i" = paste0("Stratum takes: ", cli_literal(takes), "."))
  } else {
    range <- range(x$sizes)
    header <- "Stage {stage_idx}: {.code {alloc_text}} shares
               {.code {n_text}} across the strata of each of {x$n_parents}
               parents."
    detail <- c(
      "i" = cli::format_inline(
        "Stratum takes range from {range[[1]]} to {range[[2]]}."
      )
    )
  }
  tie <- if (x$n_tied == 0L) {
    NULL
  } else if (x$n_parents == 1L) {
    c(
      "i" = "Strata with equal remainders were served by larger target,
             then in the order of their labels. The {.field tied} column of
             {.code frame_summary(design, frame, detail = \"pool\")} marks
             them."
    )
  } else {
    c(
      "i" = cli::format_inline(
        "In {x$n_tied} parent{?s}, strata with equal remainders were served
       by larger target, then in the order of their labels. The
       {.field tied} column of {.code frame_summary(design, frame, detail =
       \"pool\")} marks them."
      )
    )
  }
  inform_samplyr(
    c(
      header,
      detail,
      tie
    ),
    class = "samplyr_message_allocation",
    stage = stage_idx,
    payload = x
  )
  invisible(NULL)
}

#' Refuse a stage under `on_capped = "error"` that has short candidate pools
#'
#' `capped` is what `check_stage_targets()` found for the stage. Call before
#' any random number is used.
#' @noRd
refuse_capped_stage <- function(
  design,
  stage_idx,
  capped,
  call = caller_env()
) {
  strict <- identical(design$stages[[stage_idx]]$draw_spec$on_capped, "error")
  if (!strict || capped$n_capped == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Stage {stage_idx}: the take exceeds the pool population in
       {capped$n_capped} of {capped$n_pools} candidate pool{?s}.",
      pool_lines(capped, "Short pools"),
      "i" = "The stage sets {.code on_capped = \"error\"}, so nothing was
             drawn.",
      "i" = "Lower the take, merge the short pools in the frame, or set
             {.code on_capped = \"warn\"} to take every unit of a short
             pool."
    ),
    class = "samplyr_error_size_capped",
    call = call,
    stage = stage_idx,
    operation = "population_cap",
    payload = capped
  )
}

#' Refuse a stage whose certainty units exceed a candidate pool's take
#'
#' `overflow` is what `check_stage_targets()` found under
#' `certainty_overflow = "error"`, which `execute()` refuses with the same
#' class when it reaches the pool.
#' @noRd
refuse_certainty_overflow <- function(
  stage_idx,
  overflow,
  call = caller_env()
) {
  if (overflow$n_found == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Stage {stage_idx}: the units taken with certainty exceed the take in
       {overflow$n_found} of {overflow$n_pools} candidate pool{?s}.",
      pool_lines(overflow, "Pools"),
      "i" = "Increase {.arg n}, raise the certainty threshold, or use
             {.code certainty_overflow = \"allow\"} to take such a pool
             whole above its target."
    ),
    class = "samplyr_error_certainty_overflow",
    call = call,
    stage = stage_idx,
    payload = overflow
  )
}

#' Refuse a stage drawn by size with a candidate pool it cannot draw from
#'
#' `targets` is what `check_stage_targets()` found for the stage.
#' `execute()` refuses the same pools, with the same classes, when it
#' reaches them.
#' @noRd
refuse_mos_pools <- function(stage_idx, targets, call = caller_env()) {
  zero <- targets$zero_mos
  if (zero$n_found > 0L) {
    abort_samplyr(
      c(
        "Stage {stage_idx}: no unit with a positive measure of size is left
         to draw in {zero$n_found} of {zero$n_pools} candidate pool{?s}.",
        pool_lines(zero, "Pools without size"),
        "i" = "A draw by size needs a positive measure of size in every
               pool it draws from, after any certainty selection."
      ),
      class = "samplyr_error_mos_zero_sum",
      call = call,
      stage = stage_idx,
      payload = zero
    )
  }
  few <- targets$short_mos
  if (few$n_found > 0L) {
    abort_samplyr(
      c(
        "Stage {stage_idx}: the take exceeds the number of units with a
         positive measure of size in {few$n_found} of {few$n_pools}
         candidate pool{?s}.",
        pool_lines(few, "Pools short of sized units"),
        "i" = "A unit of size zero is never selected, so probabilities
               that sum to the take need as many units of positive size,
               after any certainty selection. Only {.val pps_poisson} caps
               them instead, and its expected size falls short."
      ),
      class = "samplyr_error_mos_positive_short",
      call = call,
      stage = stage_idx,
      payload = few
    )
  }
  invisible(NULL)
}

#' Refuse every strict stage of a schedule before anything is drawn
#'
#' `frames` holds the effective frame of each stage in `stage_ids`. A stage
#' with a reserve is judged too, since a pool's take below 2 stops its draw.
#' @noRd
refuse_capped_stages <- function(
  design,
  stage_ids,
  frames,
  call = caller_env()
) {
  for (i in seq_along(stage_ids)) {
    stage_idx <- stage_ids[[i]]
    draw <- design$stages[[stage_idx]]$draw_spec
    strict <- identical(draw$on_capped, "error")
    if (!strict && is_null(draw$reserve)) {
      next
    }
    targets <- check_stage_targets(design, stage_idx, frames[[i]])
    refuse_reserve_take(stage_idx, targets$thin_reserve, call = call)
    refuse_capped_stage(design, stage_idx, targets$capped, call = call)
  }
  invisible(NULL)
}

#' Refuse a reserve stage with a candidate pool whose take is below 2
#'
#' `thin` is what `check_stage_targets()` found for the stage. A rate or an
#' allocation sets the take per pool, so `draw()` cannot see it.
#' @noRd
refuse_reserve_take <- function(stage_idx, thin, call = caller_env()) {
  if (thin$n_found == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Stage {stage_idx}: a {.arg reserve} needs a take of at least 2 in
       every pool, and the take is below 2 in {thin$n_found} of
       {thin$n_pools} candidate pool{?s}.",
      pool_lines(thin, "Pools"),
      "i" = "With a take of 1, a list that stops at its first unit leaves
             the settlement weight at 0 / 0.",
      "i" = "Raise the rate or the stage's {.arg min_n}, or merge the small
             pools in the frame."
    ),
    class = "samplyr_error_draw_argument",
    call = call,
    stage = stage_idx,
    payload = thin
  )
}

#' Name the candidate pools a fixed take cannot fill
#' @noRd
inform_capped_pools <- function(stage_idx, x) {
  if (x$n_capped == 0L) {
    return(invisible(NULL))
  }
  inform_samplyr(
    c(
      "Stage {stage_idx}: the take exceeds the pool population in
       {x$n_capped} of {x$n_pools} candidate pool{?s}.",
      pool_lines(x, "Short pools"),
      "i" = "{.fn execute} takes every unit of a short pool and warns.
             Inspect with {.code frame_summary(design, frame, detail =
             \"pool\")}."
    ),
    class = "samplyr_message_capped_pools",
    stage = stage_idx,
    payload = x
  )
  invisible(NULL)
}

#' Require each cluster to sit inside one stratum under `nest = FALSE`
#'
#' `cluster_by(town, nest = FALSE)` declares town ids unique across the
#' strata of the stage. Ids numbered within each stratum (town 1 in every
#' county) contradict that, and so does a cluster coded into two strata. The
#' generic invariant check reports either as a stratum column that varies,
#' and a multi-stage execution reports it first as a carry conflict at stage
#' 2. This check runs before both and names the cause. Under `nest = TRUE`
#' the stage was resolved within its strata and never reaches the refusal.
#'
#' `frame` is the stage's effective frame, the rows it can reach: rows under a
#' parent the stage above cannot select can never form a cluster.
#' @noRd
check_clusters_within_strata <- function(
  design,
  entry,
  frame = entry$frame,
  call = caller_env()
) {
  spec <- design$stages[[entry$stage]]
  strata_vars <- spec$strata$vars
  cluster_vars <- spec$clusters$vars
  if (
    is_null(cluster_vars) ||
      isTRUE(spec$clusters$nest) ||
      length(strata_vars) == 0L ||
      !all(c(cluster_vars, strata_vars) %in% names(frame))
  ) {
    return(invisible(NULL))
  }
  unit_vars <- intersect(
    unique(c(collect_ancestor_cluster_vars(design, entry$stage), cluster_vars)),
    names(frame)
  )
  if (length(setdiff(strata_vars, unit_vars)) == 0L) {
    return(invisible(NULL))
  }

  pairs <- vctrs::vec_unique(vctrs::new_data_frame(
    .subset(frame, unique(c(unit_vars, strata_vars))),
    n = nrow(frame)
  ))
  # Missing keys and strata have their own refusals.
  pairs <- pairs[stats::complete.cases(pairs), , drop = FALSE]
  units <- pairs[, unit_vars, drop = FALSE]
  spanning <- vctrs::vec_duplicate_detect(units)
  if (!any(spanning)) {
    return(invisible(NULL))
  }

  offenders <- vctrs::vec_unique(units[spanning, , drop = FALSE])
  n_strata <- sum(vctrs::vec_equal(units, offenders[1L, , drop = FALSE]))
  example <- format_key_preview(offenders[1L, , drop = FALSE])
  abort_samplyr(
    c(
      "Cluster ids in {.field {cluster_vars}} repeat across strata of
       {.field {strata_vars}} in {frame_token(entry$frame_index, entry$frame_label)}.",
      "x" = "{stage_token(design, entry$stage)} declares them unique with
             {.code nest = FALSE}, so cluster {.val {example}} would join rows
             from {n_strata} strata.",
      "i" = "Clusters found in more than one stratum:
             {format_pool_sample(format_key_preview(offenders))}.",
      "i" = "If the ids are numbered within each stratum, drop
             {.code nest = FALSE}.",
      "i" = "If a cluster really spans strata, give it one stratum in the frame."
    ),
    class = "samplyr_error_frame_cluster_invariant",
    call = call
  )
}

#' Require cluster-level design variables to be constant within each unit
#'
#' A register supplied on its own is not yet restricted to one parent, so the
#' unit is the full ancestry plus this stage's cluster: `C1` under one school
#' and `C1` under another are different classes, and grouping on the local
#' identifier alone would compare their values. `frame` is the stage's
#' effective frame, so rows no selection can reach are not judged.
#' @noRd
check_register_cluster_invariants <- function(
  design,
  entry,
  frame = entry$frame,
  call = caller_env()
) {
  spec <- design$stages[[entry$stage]]
  if (is_null(spec$clusters)) {
    return(invisible(NULL))
  }
  # A listing that numbers the hits of a unit is drawn hit by hit.
  unit_vars <- intersect(
    unique(c(
      collect_ancestor_cluster_vars(design, entry$stage),
      draw_columns(seq_len(entry$stage - 1L)),
      spec$clusters$vars
    )),
    names(frame)
  )
  if (length(unit_vars) == 0) {
    return(invisible(NULL))
  }
  invariant <- setdiff(
    cluster_invariant_vars(frame, spec$draw_spec, spec$strata$vars),
    unit_vars
  )
  if (length(invariant) == 0) {
    return(invisible(NULL))
  }
  frame <- invariant_frame(frame, spec$draw_spec, spec$strata$vars)

  n_units <- vctrs::vec_unique_count(frame[, unit_vars, drop = FALSE])
  if (
    vctrs::vec_unique_count(
      frame[, unique(c(unit_vars, invariant)), drop = FALSE]
    ) ==
      n_units
  ) {
    return(invisible(NULL))
  }
  varying <- invariant[vapply(
    invariant,
    function(v) {
      vctrs::vec_unique_count(frame[, c(unit_vars, v), drop = FALSE]) != n_units
    },
    logical(1)
  )]
  if (length(varying) == 0) {
    return(invisible(NULL))
  }

  abort_samplyr(
    c(
      "{.field {varying}} {?is/are} not constant within {.field {unit_vars}}
       in {frame_token(entry$frame_index, entry$frame_label)}.",
      "x" = "{stage_token(design, entry$stage)} selects on one row per unit,
             so a value that varies inside a unit makes the selection depend
             on which row comes first.",
      "i" = "Give each unit one value, or drop the column from this frame."
    ),
    class = "samplyr_error_frame_cluster_invariant",
    call = call
  )
}

#' Pre-flight two-phase export linkage when the frame is a tbl_sample.
#'
#' Executing a design on a tbl_sample creates a phase-2 sample. Selection
#' and weighting need nothing extra, but as_svydesign() must join phase-2
#' rows back to phase-1 rows, and this reports before execution what that
#' join will find.
#'
#' The phases declare their sampling units independently: phase 1 by PSU,
#' phase 2 by household and person, with neither obliged to redeclare the
#' other's. The bridge is therefore every identifier either phase declares
#' that both samples carry, taken together as one compound key, which is
#' what resolve_phase_bridge() builds at export. Requiring the two
#' declarations to intersect would reject the ordinary case where they
#' name different levels of the same hierarchy.
#'
#' Only a phase whose later stages draw from registers of their own needs
#' this. A phase drawn from the phase-1 sample alone keeps each phase-1
#' row's position, which links the phases without any identifier.
#'
#' Warnings, not errors: validation still passes because the phase-2
#' sample itself is valid without linkage. A subsample within phase 1's
#' final-stage pools exports as phase 1's design, linked by pool, so it needs
#' no row identifier.
#' @noRd
check_phase_linkage <- function(design, frame) {
  if (!is_tbl_sample(frame)) {
    return(invisible(NULL))
  }
  if (
    !is_null(within_pool_subsample_vars(
      design,
      seq_along(design$stages),
      frame
    ))
  ) {
    return(invisible(NULL))
  }

  phase1_ids <- survey_key_vars(
    get_design(frame),
    get_stages_executed(frame),
    frame
  )
  # Before execution, declared clusters stand in for draw columns.
  phase2_ids <- unlist(lapply(design$stages, function(s) s$clusters$vars))

  # Preflight can judge only identifiers already present in phase 1.
  bridge <- intersect(unique(c(phase1_ids, phase2_ids)), names(frame))

  if (length(bridge) == 0) {
    warn_samplyr(
      c(
        "Neither phase declares a unit identifier the phase-1 sample
         carries.",
        "i" = "Executing a design on a {.cls tbl_sample} creates a
               phase-2 sample. Selection and weights work without
               identifiers, but {.fn as_svydesign} needs them to link
               the phases for two-phase variance estimation.",
        "i" = "Declare the sampling units of either phase with
               {.fn cluster_by}. The phases need not declare the same
               units."
      ),
      class = "samplyr_warning_phase_linkage"
    )
    return(invisible(NULL))
  }

  if (anyDuplicated(frame[, bridge, drop = FALSE]) > 0) {
    warn_samplyr(
      c(
        "The phase identifier{?s} {.val {bridge}} {?does/do} not uniquely
         identify rows of the phase-1 sample.",
        "i" = "{.fn as_svydesign} joins phase-2 rows back to phase-1 rows
               on every identifier either phase declares, and requires
               the phase-1 rows it reaches to be unique.",
        "i" = "Declare a finer identifier with {.fn cluster_by} in either
               phase, for example the row-level unit at the final stage."
      ),
      class = "samplyr_warning_phase_linkage"
    )
  }

  invisible(NULL)
}

#' Judge every later stage on every unit it could reach, before any draw
#'
#' Selection checks a later stage's values only inside the parents it
#' selected. A register with NA strata in 4 of 20 PSUs then failed on some
#' seeds and passed on others, and trying seeds until one passed conditioned
#' the sample on the defect. The walk treats every candidate as selected,
#' as `validate_frame()` does, and applies the same checks. Gaps between
#' registers stay tolerated, as they are at execution. The first scheduled
#' stage is left to execution, which already judges it whole or on the
#' parents a continuation realized.
#' @noRd
preflight_later_stages <- function(
  schedule,
  design,
  sample = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  # Design variables only, read by name, so no class method runs.
  keep <- unique(
    unlist(lapply(design$stages, stage_required_vars), use.names = FALSE)
  )
  # The phase a design start draws from, whose rows the PRN guard numbers.
  source <- if (is_null(sample)) {
    first <- schedule$entries[[1]]$frame
    if (is_tbl_sample(first)) first
  } else {
    sample_prev_phase(sample)$sample
  }
  # The hit numbers and phase rows too, which tell the PRN guard each row's
  # own values.
  narrow <- function(df) {
    cols <- union(
      intersect(names(df), keep),
      grep("^\\.(draw_\\d+|phase\\d+_row)$", names(df), value = TRUE)
    )
    out <- vctrs::new_data_frame(.subset(df, cols), n = nrow(df))
    if (is_null(sample) && rlang::is_reference(df, source)) {
      out[[phase_row_column(source)]] <- seq_len(nrow(df))
    }
    out
  }
  # Entries sharing one frame share its narrow copy, so linking a stage to
  # the rows of the stage above still sees one object.
  originals <- list()
  narrowed <- list()
  for (i in seq_along(schedule$entries)) {
    frame <- schedule$entries[[i]]$frame
    seen <- Position(function(f) rlang::is_reference(f, frame), originals)
    if (is.na(seen)) {
      originals <- c(originals, list(frame))
      narrowed <- c(narrowed, list(narrow(frame)))
      seen <- length(narrowed)
    }
    schedule$entries[[i]]$frame <- narrowed[[seen]]
  }

  # The first scheduled stage keeps its selection-time invariant check, which
  # already sees every unit it can reach.
  effective <- effective_register_frames(
    schedule,
    design,
    previous_sample = if (is_null(sample)) NULL else narrow(sample),
    tolerate_gaps = TRUE,
    prn_record = c(
      phase_prn_record(source, design, schedule$stages, call),
      continued_prn_record(sample, design, schedule$stages, call)
    ),
    check = function(i, frame) {
      check_clusters_within_strata(
        design,
        schedule$entries[[i]],
        frame,
        call = call
      )
      if (i > 1L) {
        check_register_cluster_invariants(
          design,
          schedule$entries[[i]],
          frame,
          call = call
        )
      }
    },
    call = call
  )
  if (length(schedule$entries) >= 2L) {
    issues <- list()
    for (i in seq_along(schedule$entries)[-1L]) {
      stage_idx <- schedule$entries[[i]]$stage
      issues <- c(
        issues,
        frame_var_issues(
          design$stages[[stage_idx]],
          effective[[i]],
          stage_idx
        )
      )
    }
    if (length(issues) > 0L) {
      report_validation_issues(issues)
    }
  }
  check_schedule_strata_known(
    schedule,
    effective,
    design,
    selected = sample,
    call = call
  )
  # Refuse a later stage's undrawable pools before any draw, whichever parents
  # are selected. The first stage refuses its own as it draws.
  for (i in seq_along(schedule$entries)) {
    stage_idx <- schedule$entries[[i]]$stage
    draw <- design$stages[[stage_idx]]$draw_spec
    strict <- identical(draw$on_capped, "error") || !is_null(draw$reserve)
    if (i == 1L && !strict) {
      next
    }
    targets <- check_stage_targets(design, stage_idx, effective[[i]])
    refuse_reserve_take(stage_idx, targets$thin_reserve, call = call)
    if (i > 1L) {
      refuse_mos_pools(stage_idx, targets, call = call)
      refuse_certainty_overflow(stage_idx, targets$overflow, call = call)
    }
    refuse_capped_stage(design, stage_idx, targets$capped, call = call)
  }
  invisible(NULL)
}

#' Refuse a size given for a stratum the stage cannot reach
#'
#' `n` and `frac` name the strata they size. A name that matches no stratum
#' was dropped without a word, so a typo in one label went unnoticed as long
#' as the true label had its own entry. Judged against every unit the stage
#' can reach: the supplied register for the first scheduled stage, which is
#' the population at a design start, and the linked candidates after it. A
#' later stage runs per parent, and a stratum absent from one parent is
#' normal, so no per-parent check could do this. Tables that describe strata
#' (`variance`, `cost`, `cv`, `importance`) may be reused across designs and
#' are not judged.
#'
#' A continuation's register usually lists the selected parents only, while
#' a take table keyed by the parent's identifier may cover every parent of
#' the first stage. An entry for a parent the sample did not select names a
#' real stratum no unit can reach, so it is not judged. Entries under the
#' selected parents still are, at every stage the continuation runs. Labels
#' are read among the strata the stage can reach, its linked candidates, so
#' the rows of a parent the sample did not select cannot make a label name
#' several strata. A label naming a stratum the supplied register holds
#' under such a parent is not judged either.
#' @param selected The sample a continuation extends, or NULL. Its executed
#'   stages say which ancestors are selected, not the columns it carries.
#' @noRd
check_schedule_strata_known <- function(
  schedule,
  effective,
  design,
  selected = NULL,
  call = caller_env()
) {
  for (i in seq_along(schedule$entries)) {
    stage_idx <- schedule$entries[[i]]$stage
    check_stage_strata_known(
      design,
      stage_idx,
      effective[[i]],
      selected = selected,
      supplied = if (i == 1L) schedule$entries[[1]]$frame,
      call = call
    )
  }
  invisible(NULL)
}

#' @param frame The units the stage can reach.
#' @param supplied The register the stage was given, when it holds more
#'   units than it can reach, or NULL.
#' @noRd
check_stage_strata_known <- function(
  design,
  stage_idx,
  frame,
  selected = NULL,
  supplied = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  spec <- design$stages[[stage_idx]]
  strata_vars <- spec$strata$vars
  if (is_null(strata_vars) || !all(strata_vars %in% names(frame))) {
    return(invisible(NULL))
  }
  present <- vctrs::vec_slice(
    frame[, strata_vars, drop = FALSE],
    unique_key_loc(frame, strata_vars)
  )
  present_keys <- make_group_key(present, strata_vars)

  # Only strata keyed by an ancestor already selected. One selected in this
  # call stays judged, even when an expanded sample carries its column.
  parent_vars <- intersect(
    strata_vars,
    collect_ancestor_cluster_vars(design, stage_idx)
  )
  completed <- if (is_null(selected)) {
    character(0)
  } else {
    unlist(lapply(
      design$stages[get_stages_executed(selected)],
      function(s) s$clusters$vars
    ))
  }
  parent_vars <- intersect(parent_vars, intersect(completed, names(selected)))
  reachable <- function(value) TRUE
  if (length(parent_vars) > 0L) {
    selected_keys <- make_group_key(
      vctrs::vec_unique(as.data.frame(selected)[parent_vars]),
      parent_vars
    )
    reachable <- function(value) {
      make_group_key(value[parent_vars], parent_vars) %in% selected_keys
    }
  }

  if (!is_null(supplied) && !all(strata_vars %in% names(supplied))) {
    supplied <- NULL
  }
  # A later stage draws within each parent, and reads a label there.
  ancestors <- intersect(
    collect_ancestor_cluster_vars(design, stage_idx),
    names(frame)
  )
  scoped <- present
  scope <- NULL
  if (length(ancestors) > 0L) {
    scope_vars <- unique(c(ancestors, strata_vars))
    scoped <- vctrs::vec_slice(
      frame[, scope_vars, drop = FALSE],
      unique_key_loc(frame, scope_vars)
    )
    scope <- make_group_key(scoped, ancestors)
  }
  resolve <- function(table) {
    resolve_stratum_columns(
      table,
      scoped,
      strata_vars,
      scope = scope,
      by_column = TRUE,
      call = call
    )
  }
  # A row read in each parent names a stratum of every parent it is in.
  read_per_parent <- function(table) {
    attr(table, "per_scope") %||% logical(nrow(table))
  }
  # A row no unit can reach may still name a stratum of the register.
  unreached <- function(table, extra) {
    if (any(extra) && !is_null(supplied)) {
      extra[extra] <- !stratum_rows_named(
        table[extra, , drop = FALSE],
        supplied,
        strata_vars
      )
    }
    extra
  }

  for (arg in c("n", "frac")) {
    value <- spec$draw_spec[[arg]]
    if (is.data.frame(value)) {
      if (!all(strata_vars %in% names(value))) {
        next
      }
      written <- value
      value <- resolve(value)
      keys <- make_group_key(value, strata_vars)
      extra <- unreached(
        written,
        !keys %in% present_keys & !read_per_parent(value) & reachable(value)
      )
      labels <- format_key_labels(
        value[extra, strata_vars, drop = FALSE],
        strata_vars
      )
    } else if (!is_null(names(value)) && length(strata_vars) == 1L) {
      written <- stats::setNames(data.frame(names(value)), strata_vars)
      named <- resolve(written)
      extra <- unreached(
        written,
        !named[[strata_vars]] %in% present_keys &
          !read_per_parent(named) &
          reachable(named)
      )
      labels <- names(value)[extra]
    } else {
      next
    }
    if (any(extra)) {
      abort_samplyr(
        c(
          "{.arg {arg}} names {sum(extra)} {?stratum/strata} that
           {stage_token(design, stage_idx)} does not have.",
          "x" = "No unit the stage can reach is in {format_pool_sample(labels)}.",
          "i" = "Check the labels against {.field {strata_vars}} in the
                 frame, or drop the entr{?y/ies}."
        ),
        class = "samplyr_error_alloc_unknown_strata",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Report structural drift between a frame and a recorded digest
#'
#' Compares the supplied frame against the population structure the
#' frame digest recorded at execution: the role-scoped fingerprint,
#' the frame size, and per-pool population sizes recomputed from the
#' frame at every stage the digest can anchor (stage 1 over the
#' universe and later stages under the recorded parents). Informational,
#' like the fingerprint check: a drifted frame remains executable.
#' @noRd
check_digest_drift <- function(digest, design, frame, fingerprint) {
  if (is_null(digest) || identical(fingerprint, "ignore")) {
    return(invisible(NULL))
  }
  diffs <- tryCatch(
    digest_frame_drift(digest, design, frame),
    error = function(e) {
      cli::format_inline(
        "the drift comparison itself failed ({conditionMessage(e)})"
      )
    }
  )
  if (length(diffs) == 0) {
    return(invisible(NULL))
  }
  msg <- c(
    "Frame structure differs from the digest recorded at execution:",
    setNames(diffs, rep("*", length(diffs))),
    "i" = "This is informational. The design remains executable, but
           replaying or extending the recorded sample on this frame
           would not reproduce it."
  )
  if (identical(fingerprint, "warn")) {
    warn_samplyr(msg, class = "samplyr_warning_digest_drift")
  } else {
    inform_samplyr(msg, class = "samplyr_message_digest_drift")
  }
  invisible(NULL)
}

#' @param parts When TRUE, return the components instead of the messages:
#'   `exact`, `missing_roles`, `roles_match`, `rows_match`, `pool_diffs` and
#'   `chance` (NULL for a check that did not run). `joint_expectation()`
#'   reads them to tell a reordered frame from a changed one.
#' @return Character vector of drift descriptions. It is empty when there is
#'   no drift.
#' @noRd
digest_frame_drift <- function(digest, design, frame, parts = FALSE) {
  rec <- digest$frames[[1]]
  as_parts <- function(
    exact = FALSE,
    missing_roles = character(0),
    roles_match = FALSE,
    pool_diffs = NULL,
    chance = NULL
  ) {
    list(
      exact = exact,
      missing_roles = missing_roles,
      roles_match = roles_match,
      rows_match = is_null(rec$n_rows) || rec$n_rows == nrow(frame),
      pool_diffs = pool_diffs,
      chance = chance
    )
  }

  # Exact content match rules out drift.
  if (
    !is_null(rec$fingerprint_exact) &&
      identical(rec$fingerprint_exact, frame_content_hash(frame))
  ) {
    return(
      if (parts) as_parts(exact = TRUE, roles_match = TRUE) else character(0)
    )
  }

  diffs <- character(0)

  role_cols <- unique(rec$roles$column)
  missing_roles <- setdiff(role_cols, names(frame))
  if (length(missing_roles) > 0) {
    diffs <- c(
      diffs,
      cli::format_inline(
        "design-relevant column{?s} {.val {missing_roles}} no longer
         present"
      )
    )
  }
  roles_match <- FALSE
  if (length(missing_roles) == 0 && !is_null(rec$fingerprint_roles)) {
    roles_match <- identical(
      rec$fingerprint_roles,
      frame_content_hash(frame, columns = role_cols)
    )
    if (!roles_match) {
      diffs <- c(
        diffs,
        "design-relevant columns changed (role-scoped fingerprint
         mismatch)"
      )
    }
  }

  if (!is_null(rec$n_rows) && rec$n_rows != nrow(frame)) {
    diffs <- c(
      diffs,
      cli::format_inline(
        "{nrow(frame)} row{?s} instead of the {rec$n_rows} recorded"
      )
    )
  }

  # Identical role content and size preserve pool structure.
  if (roles_match && rec$n_rows == nrow(frame)) {
    return(if (parts) as_parts(roles_match = TRUE) else diffs)
  }
  if (length(missing_roles) > 0) {
    return(if (parts) as_parts(missing_roles = missing_roles) else diffs)
  }

  pool_diffs <- character(0)
  parent_keys <- NULL
  for (pos in seq_along(digest$stages)) {
    st <- digest$stages[[pos]]
    spec <- design$stages[[st$stage_id]]
    label <- spec$label %||% paste("Stage", st$stage_id)
    ancestor_vars <- collect_ancestor_cluster_vars(design, st$stage_id)
    if (!all(c(ancestor_vars, st$strata) %in% names(frame))) {
      break
    }

    if (pos > 1L) {
      if (is_null(parent_keys)) {
        break
      }
      scope_keys <- digest_path_keys(
        frame,
        seq_len(nrow(frame)),
        ancestor_vars
      )
      key_of_pool <- parent_keys[
        match(st$pools$parent_unit, parent_keys$unit_id),
        "key"
      ]
    }

    rows_of_pool <- if (pos == 1L) {
      drift_pool_rows(frame, st)
    } else {
      drift_pool_rows(frame, st, scope_keys, key_of_pool)
    }
    for (p in seq_len(nrow(st$pools))) {
      # Ignore resolved pools under unselected parents.
      if (pos > 1L && is.na(key_of_pool[p])) {
        next
      }
      rows <- rows_of_pool(p)
      n_recorded <- st$pools$N[p]
      n_now <- if (identical(st$unit_level, "cluster")) {
        cluster_vars <- spec$clusters$vars
        length(unique(digest_path_keys(
          frame,
          rows,
          c(ancestor_vars, cluster_vars)
        )))
      } else {
        length(rows)
      }
      if (n_now != n_recorded) {
        parent_label <- if (pos > 1L) {
          if (length(ancestor_vars) > 1L) {
            display_path_key(key_of_pool[p])
          } else {
            key_of_pool[p]
          }
        }
        pool_label <- paste(
          c(
            if (pos > 1L) {
              paste0("under ", parent_label)
            },
            vapply(
              st$strata %||% character(0),
              function(v) paste0(v, " = ", as.character(st$pools[[v]][p])),
              character(1)
            )
          ),
          collapse = ", "
        )
        pool_diffs <- c(
          pool_diffs,
          cli::format_inline(
            "{label}{if (nzchar(pool_label)) paste0(' (', pool_label, ')')}:
             {n_now} units instead of the {n_recorded} recorded"
          )
        )
      }
    }

    sel <- st$selected
    if (
      identical(st$unit_level, "cluster") &&
        !is_null(sel) &&
        "key" %in% names(sel)
    ) {
      parent_keys <- sel[!duplicated(sel$unit_id), c("unit_id", "key")]
    } else {
      parent_keys <- NULL
    }
  }

  if (length(pool_diffs) > 5) {
    pool_diffs <- c(
      pool_diffs[1:5],
      cli::format_inline(
        "and {length(pool_diffs) - 5L} more pool difference{?s}"
      )
    )
  }

  # Compare resolved chances and role-scoped fingerprints.
  chance <- digest_chance_drift(digest, design, frame)
  if (parts) {
    return(as_parts(
      roles_match = roles_match,
      pool_diffs = pool_diffs,
      chance = chance
    ))
  }
  all_diffs <- c(diffs, pool_diffs, chance$diffs)
  if (
    length(all_diffs) > 0 && length(chance$diffs) == 0 && chance$n_compared > 0
  ) {
    all_diffs <- c(
      all_diffs,
      cli::format_inline(
        "resolved selection chances are unchanged in the
         {chance$n_compared} comparable pool{?s}"
      )
    )
  }
  all_diffs
}

#' The frame rows of each recorded pool, as the drift check counts them
#'
#' A pool's rows are those under its parent whose strata read as the pool's
#' labels. The frame is grouped once by parent and labels, and each pool is
#' looked up in the groups. A missing label on either side is compared row
#' by row instead, since a comparison with `NA` keeps the row as `NA`.
#' @param scope_keys,key_of_pool Each row's parent key and each pool's, for
#'   a stage below the first.
#' @return A function of a pool's position that returns its rows.
#' @noRd
drift_pool_rows <- function(frame, st, scope_keys = NULL, key_of_pool = NULL) {
  strata <- st$strata %||% character(0)
  # Key text, so a stratum reads alike whatever its storage and scipen.
  frame_labels <- lapply(strata, function(v) key_value_text(frame[[v]]))
  pool_labels <- lapply(strata, function(v) key_value_text(st$pools[[v]]))
  scoped <- !is_null(scope_keys)

  if (any(vapply(c(frame_labels, pool_labels), anyNA, logical(1)))) {
    return(function(p) {
      rows <- if (scoped) {
        which(scope_keys == key_of_pool[p])
      } else {
        seq_len(nrow(frame))
      }
      for (j in seq_along(strata)) {
        rows <- rows[frame_labels[[j]][rows] == pool_labels[[j]][p]]
      }
      rows
    })
  }
  if (!scoped && length(strata) == 0L) {
    all_rows <- seq_len(nrow(frame))
    return(function(p) all_rows)
  }

  as_key <- function(cols) {
    vctrs::new_data_frame(
      stats::setNames(cols, paste0("k", seq_along(cols))),
      n = length(cols[[1]])
    )
  }
  groups <- vctrs::vec_group_loc(as_key(
    c(if (scoped) list(scope_keys), frame_labels)
  ))
  at <- vctrs::vec_match(
    as_key(c(if (scoped) list(as.character(key_of_pool)), pool_labels)),
    groups$key
  )
  function(p) {
    if (is.na(at[p])) integer(0) else groups$loc[[at[p]]]
  }
}

#' Compare recorded selection chances against the design's ex-ante
#' resolution over a frame
#'
#' Pools are lined up by parent ancestry key (recorded side: the selected-trace
#' keys, while the ex-ante side uses the keys the builder retains) plus stratum
#' labels, so only pools the recorded digest can anchor are compared: stage-1
#' pools always, later pools under selected parents. Each side's retained
#' representation is expanded to a sorted chance vector. Pools whose sizes
#' differ are left to the recount. Designs the ex-ante builder refuses
#' (with-replacement or element-level parents) skip the comparison silently: the
#' structural checks have already run.
#'
#' @return list(diffs = character per-stage drift lines,
#'   n_compared = number of pools compared).
#' @noRd
digest_chance_drift <- function(digest, design, frame) {
  none <- list(diffs = character(0), n_compared = 0L)
  exante <- tryCatch(
    exante_digest(design, frame),
    error = function(e) NULL
  )
  if (is_null(exante)) {
    return(none)
  }
  ex_keys <- attr(exante, "exante_pool_keys")
  ex_ids <- vapply(exante$stages, function(s) s$stage_id, integer(1))

  strata_label_key <- function(pools, strata) {
    if (is_null(strata)) {
      rep("", nrow(pools))
    } else {
      make_group_key(pools, strata)
    }
  }
  pool_chances <- function(stg, p, rows_of) {
    pid <- stg$pools$pool_id[p]
    switch(
      stg$storage,
      constant = rep(stg$pools$chance[p], stg$pools$N[p]),
      units = sort(stg$units$chance[rows_of(pid)]),
      quantiles = {
        b <- stg$chance_distribution[rows_of(pid), , drop = FALSE]
        if (!"n_units" %in% names(b)) {
          return(NULL)
        }
        b <- b[order(b$quantile), , drop = FALSE]
        rep(b$chance, b$n_units)
      }
    )
  }

  diffs <- character(0)
  n_compared <- 0L
  parent_keys <- NULL
  for (pos in seq_along(digest$stages)) {
    st <- digest$stages[[pos]]
    ex_pos <- match(st$stage_id, ex_ids)
    rec_parent <- if (pos == 1L) {
      rep("", nrow(st$pools))
    } else if (is_null(parent_keys)) {
      rep(NA_character_, nrow(st$pools))
    } else {
      parent_keys$key[match(st$pools$parent_unit, parent_keys$unit_id)]
    }

    ex <- if (is.na(ex_pos)) NULL else exante$stages[[ex_pos]]
    ex_match <- rep(NA_integer_, nrow(st$pools))
    comparable <- logical(nrow(st$pools))
    if (
      !is_null(ex) &&
        st$frame_ref == 1L &&
        identical(st$chance_kind, ex$chance_kind)
    ) {
      rec_key_df <- data.frame(
        .parent = rec_parent,
        .stratum = strata_label_key(st$pools, st$strata)
      )
      rec_key <- make_group_key(rec_key_df, names(rec_key_df))
      ex_key_df <- data.frame(
        .parent = ex_keys[[ex_pos]],
        .stratum = strata_label_key(ex$pools, ex$strata)
      )
      ex_match <- match(
        rec_key,
        make_group_key(ex_key_df, names(ex_key_df))
      )
      comparable <- !is.na(rec_parent) &
        !is.na(ex_match) &
        st$pools$chance_status != "unavailable"
    }

    n_stage <- 0L
    n_drifted <- 0L
    max_diff <- 0
    rec_rows <- chance_rows_by_pool(st)
    ex_rows <- if (!is_null(ex)) chance_rows_by_pool(ex)
    for (p in which(comparable)) {
      rec_ch <- pool_chances(st, p, rec_rows)
      ex_ch <- pool_chances(ex, ex_match[p], ex_rows)
      if (
        is_null(rec_ch) ||
          is_null(ex_ch) ||
          anyNA(rec_ch) ||
          length(rec_ch) != length(ex_ch)
      ) {
        next
      }
      n_stage <- n_stage + 1L
      d <- max(abs(sort(rec_ch) - ex_ch))
      if (d > 1e-9) {
        n_drifted <- n_drifted + 1L
        max_diff <- max(max_diff, d)
      }
    }
    n_compared <- n_compared + n_stage
    if (n_drifted > 0) {
      spec <- design$stages[[st$stage_id]]
      label <- spec$label %||% paste("Stage", st$stage_id)
      diffs <- c(
        diffs,
        cli::format_inline(
          "{label}: selection chances differ in {n_drifted} of
           {n_stage} comparable pool{?s} (largest difference
           {signif(max_diff, 2)})"
        )
      )
    }

    sel <- st$selected
    if (
      identical(st$unit_level, "cluster") &&
        !is_null(sel) &&
        "key" %in% names(sel)
    ) {
      parent_keys <- sel[!duplicated(sel$unit_id), c("unit_id", "key")]
    } else {
      parent_keys <- NULL
    }
  }
  list(diffs = diffs, n_compared = n_compared)
}

#' The rows of a stage's unit chances or chance bins that belong to a pool
#'
#' Grouped once by pool id. A missing id, or ids of another type than the
#' pool's, are compared row by row as before, since `==` then reads them
#' differently from a grouping.
#' @return A function of a pool id that returns the rows, in order, or a
#'   logical mask when compared row by row.
#' @noRd
chance_rows_by_pool <- function(stg) {
  table <- switch(
    stg$storage %||% "",
    units = stg$units,
    quantiles = stg$chance_distribution
  )
  ids <- table$pool_id
  by_row <- function(pid) ids == pid
  if (
    is_null(ids) ||
      anyNA(ids) ||
      !identical(typeof(ids), typeof(stg$pools$pool_id))
  ) {
    return(by_row)
  }
  groups <- vctrs::vec_group_loc(ids)
  function(pid) {
    if (is.na(pid)) {
      return(by_row(pid))
    }
    at <- vctrs::vec_match(pid, groups$key)
    if (is.na(at)) integer(0) else groups$loc[[at]]
  }
}

#' Compare a frame against a stored fingerprint and report differences
#'
#' Designs restored with read_design() carry the fingerprint written by
#' write_design(..., frame =) in the "frame_info" attribute. The
#' comparison is informational only. Executing a design on a different
#' frame is a supported workflow, so a mismatch must never fail
#' validation.
#' @noRd
check_frame_fingerprint <- function(design, frames, fingerprint) {
  if (identical(fingerprint, "ignore")) {
    return(invisible(NULL))
  }
  diffs <- fingerprint_diffs(attr(design, "frame_info"), frames)
  if (length(diffs) == 0) {
    return(invisible(NULL))
  }

  # Leave differing counts to the detail bullet.
  msg <- c(
    "{cli::qty(length(frames))}Frame{?s} differ{?s/} from what was recorded
     when the design was saved:",
    setNames(diffs, rep("*", length(diffs))),
    "i" = "This is informational. The design remains executable on any
           {cli::qty(length(frames))}frame{?s} that pass{?es/} the variable
           checks."
  )
  if (identical(fingerprint, "warn")) {
    warn_samplyr(msg, class = "samplyr_warning_frame_fingerprint")
  } else {
    inform_samplyr(msg, class = "samplyr_message_frame_fingerprint")
  }
  invisible(NULL)
}

#' Say how much of a continuation's register lies under unselected parents
#'
#' A listing often covers more than the units the sample selected, and
#' `execute()` sets the rest aside without a word, which is right for
#' execution. Asked to judge the register, `validate_frame()` says so once,
#' since rows the user expected to be sampled from may be among them.
#' @noRd
inform_unselected_rows <- function(schedule, effective, partial_sample) {
  if (is_null(partial_sample) || length(schedule$entries) == 0L) {
    return(invisible(NULL))
  }
  supplied <- nrow(schedule$entries[[1]]$frame)
  kept <- nrow(effective[[1]])
  set_aside <- supplied - kept
  if (set_aside <= 0L) {
    return(invisible(NULL))
  }
  inform_samplyr(
    c(
      "i" = "{set_aside} of {supplied} row{?s} of the register for
             {stage_token(get_design(partial_sample), schedule$entries[[1]]$stage)}
             belong to units the sample did not select.",
      " " = "{.fn execute} sets them aside and samples from the other
             {kept}."
    ),
    class = "samplyr_message_frame_unselected_rows"
  )
  invisible(NULL)
}

#' Refuse a call that draws below a reserve that is not settled
#'
#' A later stage drawn inside every listed unit would also draw inside
#' reserve units the field never released.
#' @noRd
check_reserve_order <- function(
  design,
  stages,
  sample = NULL,
  call = caller_env()
) {
  k <- reserve_stage_of(design)
  if (is.na(k) || !any(stages > k)) {
    return(invisible(NULL))
  }
  listed_now <- k %in% stages
  listed_before <- !is_null(sample) &&
    k %in% get_stages_executed(sample) &&
    is_null(sample_reserve_settlement(sample))
  if (!listed_now && !listed_before) {
    return(invisible(NULL))
  }
  below <- stages[stages > k]
  abort_samplyr(
    c(
      "Stage {k} lists a reserve, so the stages below it wait until it is
       settled.",
      "x" = "This call would draw {cli::qty(length(below))}stage{?s}
             {below} inside every listed unit, including reserve units the
             field never released.",
      "i" = if (listed_now) {
        "Execute through stage {k} with {.code stages = {k}}, settle it
         with {.code execute(sample, response_status = col)}, then continue
         from the settled sample."
      } else {
        "Settle the reserve with
         {.code execute(sample, response_status = col)}, then continue from
         the settled sample."
      }
    ),
    class = "samplyr_error_reserve_unsettled",
    call = call
  )
}

#' How a frame departs from the record a digest keeps of it, or NULL
#'
#' Missing design columns, another row count, then another fingerprint of
#' the design columns, which also moves with the row order and the column
#' types. `differs` gives the problem a different fingerprint amounts to,
#' or NULL when the caller can still use the frame.
#' @noRd
frame_record_problem <- function(rec, frame, differs) {
  role_cols <- unique(rec$roles$column)
  missing <- setdiff(role_cols, names(frame))
  if (length(missing) > 0) {
    return(cli::format_inline(
      "Design column{?s} {.val {missing}} {?is/are} missing."
    ))
  }
  if (!is_null(rec$n_rows) && rec$n_rows != nrow(frame)) {
    return(cli::format_inline(
      "It has {nrow(frame)} row{?s} where the sample was drawn from
       {rec$n_rows}."
    ))
  }
  if (
    !is_null(rec$fingerprint_roles) &&
      !identical(
        rec$fingerprint_roles,
        frame_content_hash(frame, columns = role_cols)
      )
  ) {
    return(differs())
  }
  NULL
}

#' Why a frame whose fingerprint differs cannot be used, or NULL when it can
#'
#' `order_matters = FALSE` skips the row-order rule, for a reader of
#' first-order chances only.
#' @noRd
joint_frame_difference <- function(
  digest,
  design,
  frame,
  ref,
  stages,
  order_matters = TRUE
) {
  if (!identical(ref, 1L)) {
    return(paste(
      "Its design columns differ from the recorded register, and pools of a",
      "separately supplied register cannot be compared."
    ))
  }
  parts <- digest_frame_drift(digest, design, frame, parts = TRUE)
  if (length(parts$pool_diffs) > 0) {
    return("Its pools differ in size from the ones the sample was drawn from.")
  }
  chance <- parts$chance
  if (is_null(chance) || chance$n_compared == 0L) {
    return("Its design columns differ and its pools could not be compared.")
  }
  if (length(chance$diffs) > 0) {
    return(paste(
      "Its selection chances differ from the ones the sample was drawn",
      "with, so a design value changed."
    ))
  }
  if (!order_matters) {
    return(NULL)
  }
  # Only a stage given a matrix depends on the row order here.
  stages <- Filter(
    function(i) {
      stage_has_joint_matrix(design$stages[[i]]$draw_spec)
    },
    stages
  )
  ordered <- vapply(
    stages,
    function(i) joint_order_dependent(design$stages[[i]]$draw_spec),
    logical(1)
  )
  if (any(ordered)) {
    return(cli::format_inline(
      "Its design columns differ, and stage{?s} {stages[ordered]} use{?s/}
       an order-dependent method whose joint probabilities are those of the
       row order."
    ))
  }
  NULL
}

#' Methods whose joint probabilities depend on the order of the pool
#'
#' Registered custom methods are counted among them, since samplyr cannot
#' know how they use the order.
#' @noRd
joint_order_dependent <- function(draw_spec) {
  draw_spec$method %in%
    c(systematic_methods, "pps_chromy") ||
    !is_null(draw_spec$method_type)
}

#' Does joint_expectation() compute a matrix for this stage?
#'
#' A method with joint probabilities of its own, or a registered one, whose
#' `joint_fn` gives them. Other stages are returned as `NULL`.
#' @noRd
stage_has_joint_matrix <- function(draw_spec) {
  draw_spec$method %in% jip_methods || !is_null(draw_spec$method_type)
}
