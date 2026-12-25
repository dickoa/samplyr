#' A replicate part skips its integrity record and digest validation. The
#' stacked sample gets both.
#' @noRd
execute_design <- function(
  design,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "summary",
  digest_depth = Inf,
  replicate_part = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  stages <- schedule$stages
  frames <- schedule_frames(schedule)

  # Fingerprint the supplied frame before phase preparation.
  supplied_frames <- frames

  prev_phase <- NULL
  for (i in seq_along(frames)) {
    prepared <- prepare_multiphase_frame(frames[[i]])
    frames[[i]] <- prepared$frame
    if (!is_null(prepared$prev_phase)) {
      prev_phase <- prepared$prev_phase
    }
  }

  # Validate phase keys before clustering can collapse rows.
  phase_link_vars <- phase_link_vars_of(prev_phase)
  check_phase_key_invariance(schedule, design, phase_link_vars, prev_phase)

  loop <- run_stage_loop(
    design,
    schedule,
    frames,
    state = list(cluster_vars = character(0), prn_record = NULL),
    phase1 = prev_phase$sample,
    phase_link_vars = phase_link_vars,
    frame_digest = frame_digest,
    call = call
  )
  current_sample <- loop$sample
  empty_parents <- loop$empty_parents
  empty_pools <- loop$empty_pools
  prn_record <- loop$prn_record
  stage_traces <- loop$traces
  stage_used_frames <- loop$used_frames

  panel_assignment <- NULL
  if (!is_null(panels) && nrow(current_sample) > 0) {
    assigned <- assign_panels_after_draw(
      current_sample,
      panels,
      design,
      panels$stage %||% stages[1],
      stages,
      c(empty_parents, empty_pools),
      call = call
    )
    current_sample <- assigned$sample
    empty_parents <- panel_empty_parents(
      empty_parents,
      assigned$units,
      assigned$key_vars
    )
    empty_pools <- panel_empty_parents(
      empty_pools,
      assigned$units,
      assigned$key_vars
    )
    panel_assignment <- assigned$record
  }

  if (!is_null(prev_phase)) {
    current_sample <- refold_phase_weight(current_sample, call = call)
  }

  digest <- NULL
  if (!identical(frame_digest, "none")) {
    # Digest failure must not discard a valid sample.
    digest <- tryCatch(
      build_frame_digest(
        design = design,
        stage_ids = stages,
        stage_traces = stage_traces,
        stage_frames = stage_used_frames,
        input_frames = supplied_frames,
        mode = frame_digest,
        sample = current_sample,
        depth = digest_depth,
        validate = !replicate_part
      ),
      error = function(e) {
        warn_samplyr(
          c(
            "The frame digest could not be recorded for this execution.",
            "i" = cli_literal(conditionMessage(e))
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }

  result <- new_tbl_sample(
    data = current_sample,
    design = design,
    stages_executed = stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(current_sample),
      executed_at = Sys.time(),
      panels = panels$k,
      panel_assignment = panel_assignment,
      prev_phase = prev_phase,
      execution_environment = execution_environment,
      integrity = if (!replicate_part) {
        sample_integrity_record(current_sample, design, stages)
      },
      frame_digest = digest,
      frame_schedule = schedule_record(schedule),
      empty_parents = empty_parents,
      empty_pools = empty_pools,
      emptied = loop$emptied,
      prn_record = prn_record,
      stream_stages = loop$stream_stages,
      unit_columns = loop$unit_columns
    )
  )
  inform_prn_repeated_parent(result)
  result
}

#' Cut a replicated previous phase given again as a frame to the replicate of
#' the sample
#'
#' A sample cut to one replicate has a previous phase cut to the same
#' replicate. A frame that holds every replicate of that phase is cut too,
#' so the stages below read the units of the replicate only.
#' @noRd
cut_phase1_frames <- function(frames, prev_phase) {
  r <- attr(prev_phase$sample, "metadata")$extracted_from$replicate
  if (is_null(r)) {
    return(frames)
  }
  lapply(frames, function(f) {
    if (!is_tbl_sample(f) || !has_multiple_replicates(f)) {
      return(f)
    }
    cut <- normalize_extracted_replicate(f[f$.replicate %in% r, ], r = r)
    if (stage_reads_phase1(cut, prev_phase)) cut else f
  })
}

#' A replicate part skips its integrity record and digest validation. The
#' stacked sample gets both.
#' @noRd
execute_continuation <- function(
  sample,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "none",
  replicate_part = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (!replicate_part) {
    sample <- normalize_extracted_replicate(sample)
  }
  design <- get_design(sample)
  executed <- get_stages_executed(sample)
  stages <- schedule$stages
  frames <- cut_phase1_frames(
    schedule_frames(schedule),
    sample_prev_phase(sample)
  )
  for (i in seq_along(frames)) {
    schedule$entries[[i]]$frame <- frames[[i]]
  }

  parent_meta <- attr(sample, "metadata")
  phase_link_vars <- phase_link_vars_of(sample_prev_phase(sample))

  current_sample <- as.data.frame(sample)
  prn_record <- parent_meta$prn_record
  # A valid assignment needs both its record and `.panel`.
  has_record <- !is_null(sample_panel_record(sample))
  has_column <- ".panel" %in% names(current_sample)

  # A continuation cannot replace a frozen panel assignment.
  if (!is_null(panels) && (has_record || has_column)) {
    abort_samplyr(
      c(
        "{.arg panels} cannot be given for a sample that already has panels.",
        "x" = "Panels are assigned once, and the units of later stages have the
               panel of their ancestor.",
        "i" = "Omit {.arg panels} to keep the assignment of the master draw."
      ),
      class = "samplyr_error_panels_already_assigned",
      call = call
    )
  }

  # Reject incomplete inherited assignments.
  if (!identical(has_record, has_column)) {
    abort_samplyr(
      c(
        "This sample's panel assignment is incomplete.",
        "x" = if (has_record) {
          "The sample has an assignment record but no {.field .panel} column."
        } else {
          "The sample has a {.field .panel} column but no assignment record."
        },
        "i" = "Occasions are computed from the pools, blocks and quotas of the
               record, and {.field .panel} gives the panel of each unit. A
               sample with only one of them cannot be activated or replayed.",
        "i" = "A design column is lost when a sample is modified after
               execution. Continue the sample as returned by {.fn execute}."
      ),
      class = "samplyr_error_panel_assignment_incomplete",
      call = call
    )
  }
  # Take the previous-phase weight back out of `.weight`, so later stages
  # compound each row's own weight as one call does.
  phase1 <- sample_prev_phase(sample)$sample
  phase_row <- if (is_tbl_sample(phase1)) phase_row_column(phase1)
  unfold <- !is_null(phase_row) && phase_row %in% names(current_sample)
  if (unfold) {
    phase_weight <- phase1$.weight[current_sample[[phase_row]]]
    current_sample$.weight <- current_sample$.weight / phase_weight
    current_sample$._prev_phase_weight <- phase_weight
  }
  prepare <- function(frame, current_sample) {
    # The previous phase's sample, given again to continue a later phase,
    # has the row positions and hit numbers read at its first stages.
    if (stage_reads_phase1(frame, sample_prev_phase(sample))) {
      frame <- with_phase_carried_columns(frame)
    }
    # Avoid collisions with inherited sample metadata, but keep the draws of
    # a derived listing and the columns copied by a phase.
    internal <- setdiff(
      samplyr_internal_cols(frame),
      c(
        stage_columns(names(current_sample), "draw"),
        grep("^\\.phase[0-9]+_(row|draw_[0-9]+)$", names(frame), value = TRUE)
      )
    )
    if (length(internal) > 0L) {
      frame <- frame[, setdiff(names(frame), internal), drop = FALSE]
    }
    if (unfold && phase_row %in% names(frame)) {
      frame$._prev_phase_weight <- phase1$.weight[frame[[phase_row]]]
    }
    frame
  }
  loop <- run_stage_loop(
    design,
    schedule,
    frames,
    state = list(
      sample = current_sample,
      previous_stage_idx = max(executed),
      cluster_vars = collect_ancestor_cluster_vars(design, stages[1]),
      prn_record = prn_record,
      unit_columns = sample_unit_columns(sample, design, max(executed))
    ),
    phase1 = sample_prev_phase(sample)$sample,
    phase_link_vars = phase_link_vars,
    frame_digest = frame_digest,
    prepare = prepare,
    call = call
  )
  current_sample <- loop$sample
  empty_parents <- loop$empty_parents
  empty_pools <- loop$empty_pools
  prn_record <- loop$prn_record
  stage_traces <- loop$traces
  stage_used_frames <- loop$used_frames
  input_frames_used <- loop$input_frames

  panel_assignment <- sample_panel_record(sample)
  inherited_empty <- parent_meta$empty_parents
  inherited_pools <- parent_meta$empty_pools
  if (!is_null(panels) && nrow(current_sample) > 0) {
    # A unit whose later stages found nothing is still a unit of its panel.
    assigned <- assign_panels_after_draw(
      current_sample,
      panels,
      design,
      panels$stage %||% c(executed, stages)[1],
      c(executed, stages),
      c(inherited_empty, empty_parents, inherited_pools, empty_pools),
      call = call
    )
    current_sample <- assigned$sample
    inherited_empty <- panel_empty_parents(
      inherited_empty,
      assigned$units,
      assigned$key_vars
    )
    empty_parents <- panel_empty_parents(
      empty_parents,
      assigned$units,
      assigned$key_vars
    )
    inherited_pools <- panel_empty_parents(
      inherited_pools,
      assigned$units,
      assigned$key_vars
    )
    empty_pools <- panel_empty_parents(
      empty_pools,
      assigned$units,
      assigned$key_vars
    )
    panel_assignment <- assigned$record
  }

  current_sample <- refold_phase_weight(current_sample, call = call)

  digest <- NULL
  if (!identical(frame_digest, "none")) {
    # Extend only a digest that still describes its sample.
    prior <- read_frame_digest(sample)
    if (!is_null(prior) && !identical(prior$status, "invalidated")) {
      digest <- tryCatch(
        merge_continuation_digest(
          prior,
          design,
          stages,
          stage_traces = stage_traces,
          stage_frames = stage_used_frames,
          input_frames = input_frames_used,
          # One occasion's draw is a part of its master, whose completed
          # rows are numbered when the occasions are bound.
          sample = if (!isTRUE(parent_meta$cohort_view)) current_sample
        ),
        error = function(e) {
          warn_samplyr(
            c(
              "The frame digest could not be extended for this
             continuation.",
              "i" = cli_literal(conditionMessage(e))
            ),
            class = "samplyr_warning_digest_unavailable"
          )
          NULL
        }
      )
    }
  }

  result <- new_tbl_sample(
    data = current_sample,
    design = design,
    stages_executed = c(executed, stages),
    seed = seed,
    metadata = list(
      n_selected = nrow(current_sample),
      executed_at = Sys.time(),
      panels = panels$k %||% parent_meta$panels,
      panel_assignment = panel_assignment,
      frame_digest = digest,
      continued_from = continuation_parent_record(sample),
      # Preserve the earlier phase link across stage continuation.
      prev_phase = sample_prev_phase(sample),
      execution_environment = execution_environment,
      integrity = if (!replicate_part) {
        sample_integrity_record(current_sample, design, c(executed, stages))
      },
      frame_schedule = schedule_record(schedule),
      empty_parents = c(inherited_empty, empty_parents),
      # The value is unknown for a parent without the record.
      empty_pools = if (!is_null(inherited_pools)) {
        c(inherited_pools, empty_pools)
      },
      emptied = loop$emptied %||% parent_meta$emptied,
      prn_record = prn_record,
      # Unknown when the parent has no record of its own stages.
      stream_stages = if (!is_null(parent_meta$stream_stages)) {
        c(parent_meta$stream_stages, loop$stream_stages)
      },
      unit_columns = loop$unit_columns,
      # `reserve_settlement` is kept and replayed by the call that finalized it.
      reserve_settlement = if (!is_null(sample_reserve_settlement(sample))) {
        utils::modifyList(
          sample_reserve_settlement(sample),
          list(carried = TRUE)
        )
      }
    )
  )
  # Only a sample with recorded units has the record.
  attr(result, "metadata")$dispositions <- carry_dispositions(
    drop_replaced_columns(
      sample_dispositions(sample),
      as.data.frame(sample),
      current_sample,
      design
    )
  )
  inform_prn_repeated_parent(result)
  result
}

#' The call continued by a continuation, as required by its receipt
#'
#' The parent's metadata, plus the fields required by a chained receipt to
#' replay that call and absent from the metadata: the seed and stages,
#' attributes of the parent replaced in the continuation, and whether the
#' parent was modified, which determines whether a replay can rebuild what
#' was continued.
#' @noRd
continuation_parent_record <- function(sample) {
  record <- attr(sample, "metadata") %||% list()
  record$seed <- attr(sample, "seed")
  record$stages_executed <- get_stages_executed(sample)
  status <- sample_realization_status(sample)
  record$realization_modified <- !status$ok
  record$realization_changes <- union(status$mods, status$inherited)
  if (!sample_order_intact(sample)) {
    record$reordered <- TRUE
  }
  record
}

#' Phase number of a sample (1 + length of its prev_phase chain)
#' @noRd
sample_phase_number <- function(x) {
  n <- 1L
  prev <- sample_prev_phase(x)
  while (is.list(prev) && is_tbl_sample(prev$sample)) {
    n <- n + 1L
    prev <- sample_prev_phase(prev$sample)
  }
  n
}

#' @noRd
prepare_multiphase_frame <- function(frame) {
  rlang::local_error_call(caller_env())
  if (!is_tbl_sample(frame)) {
    return(list(frame = frame, prev_phase = NULL))
  }
  check_weight_contract_execute(frame, "execute")
  check_dispositions_kept(frame, "execute", call = caller_env())
  check_reserve_settled(
    frame,
    "execute",
    action = "draw a new phase from",
    call = caller_env()
  )
  frame <- normalize_extracted_replicate(frame)

  prev_phase_sample <- frame
  prev_phase <- list(
    design = get_design(frame),
    stages = get_stages_executed(frame),
    sample = prev_phase_sample
  )

  frame$._prev_phase_weight <- frame$.weight
  row_col <- phase_row_column(frame)
  hits <- as.data.frame(frame)[names(phase_draw_columns(frame))]
  names(hits) <- phase_draw_columns(frame)

  internal <- samplyr_internal_cols(frame)
  frame[internal] <- NULL
  frame <- as.data.frame(frame)
  # Each phase-2 row keeps the position of the phase-1 row it came from,
  # and the hit it belongs to under a stage that can repeat a unit.
  frame[[row_col]] <- seq_len(nrow(frame))
  frame[names(hits)] <- hits

  list(frame = frame, prev_phase = prev_phase)
}

#' @noRd
validate_design_complete <- function(design, call = rlang::caller_env()) {
  if (length(design$stages) == 0) {
    abort_samplyr(
      "The design has no stage. Specify one with {.fn draw}.",
      call = call,
      class = "samplyr_error_stage_incomplete"
    )
  }

  for (i in seq_along(design$stages)) {
    stage <- design$stages[[i]]
    if (is_null(stage$draw_spec)) {
      label <- stage$label %||% paste("Stage", i)
      abort_samplyr(
        "{.val {label}} has no {.fn draw}. Each stage must end with {.fn draw}.",
        call = call,
        class = "samplyr_error_stage_incomplete"
      )
    }
    if (identical(stage$draw_spec$method_probabilities, "unknown")) {
      abort_unknown_probabilities(stage$draw_spec$method, call = call)
    }
    validate_stored_draw_spec(stage, call = call)
  }
  check_design_stage_constraints(design$stages, call = call)
  invisible(TRUE)
}

#' The checks stratify_by() applies, on a stage's stored strata
#' @noRd
validate_stored_strata <- function(strata, call = rlang::caller_env()) {
  if (is_null(strata)) {
    return(invisible(NULL))
  }
  alloc <- check_alloc_method(strata$alloc, call = call)
  aux <- Map(
    function(value, col, arg) {
      if (is_null(value)) {
        return(NULL)
      }
      coerce_aux_input(value, strata$vars, col, arg, call = call)
    },
    strata[c("variance", "cost", "cv", "importance")],
    c("var", "cost", "cv", "importance"),
    c("variance", "cost", "cv", "importance")
  )
  validate_stratify_args(
    alloc = alloc,
    variance = aux$variance,
    cost = aux$cost,
    cv = aux$cv,
    importance = aux$importance,
    power = strata$power,
    vars = strata$vars,
    call = call
  )
  invisible(NULL)
}

#' @noRd
validate_stored_draw_spec <- function(stage, call = rlang::caller_env()) {
  draw_spec <- stage$draw_spec
  validate_stored_strata(stage$strata, call = call)
  resolved_method <- resolve_draw_method(draw_spec$method, call = call)
  method <- resolved_method$method
  custom_spec <- resolved_method$custom_spec

  validate_draw_configuration(
    n = draw_spec$n,
    frac = draw_spec$frac,
    method = method,
    mos = draw_spec$mos,
    prn = draw_spec$prn,
    min_n = draw_spec$min_n,
    max_n = draw_spec$max_n,
    certainty_size = draw_spec$certainty_size,
    certainty_prop = draw_spec$certainty_prop,
    round = draw_spec$round,
    certainty_overflow = draw_spec$certainty_overflow,
    on_empty = draw_spec$on_empty,
    on_capped = draw_spec$on_capped %||% "warn",
    reserve = draw_spec$reserve,
    has_alloc = !is_null(stage$strata) && !is_null(stage$strata$alloc),
    alloc = stage$strata$alloc,
    strata_vars = stage$strata$vars,
    aux = draw_spec$aux,
    bounds = draw_spec$bounds,
    spread = draw_spec$spread,
    custom_spec = custom_spec,
    warn_ignored = FALSE,
    certainty_plan = draw_spec$certainty_plan,
    call = call
  )
  invisible(NULL)
}

#' Draw a run of stages in order, each linked to the sample above it
#'
#' Shared by a fresh draw and a continuation. `state` contains the sample drawn
#' so far, the stage above, the cluster columns above and the PRN record, all
#' empty for a fresh draw. `prepare` adjusts each supplied frame, given the
#' sample so far, before it is linked. The input, used and traced frames are
#' kept only when a digest is recorded.
#' @noRd
run_stage_loop <- function(
  design,
  schedule,
  frames,
  state,
  phase1,
  phase_link_vars,
  frame_digest,
  prepare = function(frame, current_sample) frame,
  call
) {
  rlang::local_error_call(call)
  stages <- schedule$stages
  current_sample <- state$sample
  previous_stage_idx <- state$previous_stage_idx
  # Columns with one value per unit of the stage above, and the register
  # columns judged so far.
  above <- state$unit_columns$vars %||% character(0)
  seen <- state$unit_columns$judged %||% character(0)
  all_prior_cluster_vars <- state$cluster_vars
  prn_record <- state$prn_record
  empty_parents <- list()
  empty_pools <- list()
  emptied <- NULL
  stream_stages <- integer(0)
  collect_trace <- !identical(frame_digest, "none")
  stage_traces <- if (collect_trace) vector("list", length(stages))
  stage_used_frames <- if (collect_trace) vector("list", length(stages))
  input_frames <- if (collect_trace) vector("list", length(stages))

  for (i in seq_along(stages)) {
    stage_idx <- stages[i]
    frame <- prepare(frames[[i]], current_sample)
    if (collect_trace) {
      input_frames[[i]] <- frame
    }
    stage_spec <- design$stages[[stage_idx]]
    prev_stage_for_frame <- if (is_null(previous_stage_idx)) {
      NULL
    } else {
      design$stages[[previous_stage_idx]]
    }

    is_final_stage_of_execution <- (i == length(stages))
    is_final_stage_of_design <- (stage_idx == length(design$stages))
    is_final_stage <- is_final_stage_of_execution || is_final_stage_of_design

    hits_listed <- stage_frame_lists_hits(design, stage_idx, frame, phase1)
    if (!is_null(current_sample)) {
      entry <- schedule$entries[[i]]
      carried <- setdiff(
        intersect(above, names(current_sample)),
        c(names(frame), collect_ancestor_cluster_vars(design, stage_idx))
      )
      linked <- link_stage_frame(
        frame,
        current_sample,
        design = design,
        stage_idx = stage_idx,
        frame_index = entry$frame_index,
        frame_label = entry$frame_label,
        phase_link_vars = phase_link_vars,
        unit_vars = carried
      )
      above <- carried
      frame <- linked$frame
      empty_parents <- add_empty_parents(
        empty_parents,
        stage_idx,
        linked$empty_parents,
        linked$empty_rows
      )
    }

    above <- union(schedule$entries[[i]]$unit_columns, above)
    seen <- union(seen, names(frame))
    rng_before <- random_stream_state()
    step <- execute_single_stage(
      frame = frame,
      stage_spec = stage_spec,
      stage_num = stage_idx,
      previous_sample = current_sample,
      previous_stage_spec = prev_stage_for_frame,
      is_final_stage = is_final_stage,
      all_prior_cluster_vars = all_prior_cluster_vars,
      parent_levels = ancestor_cluster_levels(design, stage_idx),
      inherited_strata = collect_ancestor_strata_vars(design, stage_idx),
      trace_mode = frame_digest
    )
    if (!identical(rng_before, random_stream_state())) {
      stream_stages <- c(stream_stages, as.integer(stage_idx))
    }
    empty_pools <- add_empty_pools(
      empty_pools,
      stage_idx,
      step$empty_pools,
      current_sample
    )
    # The stage that emptied the sample, and the sample it emptied.
    if (
      nrow(step$sample) == 0L &&
        !is_null(current_sample) &&
        nrow(current_sample) > 0L
    ) {
      emptied <- list(
        stage = as.integer(stage_idx),
        parents_empty = nrow(frame) == 0L,
        rows = as.data.frame(current_sample)
      )
    }
    current_sample <- step$sample
    prn_record <- add_prn_record(
      prn_record,
      prn_record_entry(
        design,
        stage_idx,
        current_sample,
        executed = TRUE,
        hits_listed = hits_listed
      )
    )
    if (collect_trace) {
      stage_traces[[i]] <- step$trace
      stage_used_frames[[i]] <- step$frame
    }

    # An empty random-size draw ends the selection.
    if (nrow(current_sample) == 0) {
      break
    }

    if (!is_null(stage_spec$clusters)) {
      all_prior_cluster_vars <- unique(c(
        all_prior_cluster_vars,
        stage_spec$clusters$vars
      ))
    }
    previous_stage_idx <- stage_idx
  }

  list(
    sample = current_sample,
    empty_parents = empty_parents,
    empty_pools = empty_pools,
    emptied = emptied,
    prn_record = prn_record,
    stream_stages = stream_stages,
    traces = stage_traces,
    used_frames = stage_used_frames,
    input_frames = input_frames,
    unit_columns = list(
      stage = as.integer(previous_stage_idx),
      vars = above,
      judged = seen
    )
  )
}

#' Assign panels to the units a draw selected
#'
#' A unit whose later stages found nothing is still a unit of its panel, as
#' it is when the later stages are drawn after the assignment, so the units
#' recorded in `empty` take part. Returns the drawn rows with their panels,
#' every assigned unit, the assignment keys and the record.
#' @noRd
assign_panels_after_draw <- function(
  sample,
  panels,
  design,
  assignment_stage,
  stages,
  empty,
  call
) {
  check_cohort_stages(panels, design, assignment_stage, stages, call = call)
  context <- panel_assignment_context(
    design,
    assignment_stage,
    sample,
    call = call
  )
  gone <- vanished_assignment_units(empty, sample, context)
  units <- if (nrow(gone) > 0L) vctrs::vec_rbind(sample, gone) else sample
  assigned <- assign_panels(units, panels, context, call = call)
  list(
    sample = if (nrow(gone) > 0L) {
      vctrs::vec_slice(assigned$sample, seq_len(nrow(sample)))
    } else {
      assigned$sample
    },
    units = assigned$sample,
    key_vars = context$key_vars,
    record = assigned$record
  )
}

#' Fold the previous-phase weight stored in each row back into `.weight`
#' @noRd
refold_phase_weight <- function(sample, call) {
  if (!"._prev_phase_weight" %in% names(sample)) {
    return(sample)
  }
  sample$.weight <- sample$.weight * sample$._prev_phase_weight
  sample$._prev_phase_weight <- NULL
  check_compound_weights(sample$.weight, call = call)
  sample
}
