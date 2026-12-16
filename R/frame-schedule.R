# Build one stage-to-frame schedule before consuming RNG state.

#' Diagnostic name for a stage
#' @noRd
stage_token <- function(design, stage_idx) {
  label <- design$stages[[stage_idx]]$label
  if (is_null(label)) {
    paste0("stage ", stage_idx)
  } else {
    paste0("stage ", stage_idx, " \"", label, "\"")
  }
}

#' Diagnostic name for a supplied frame
#' @noRd
frame_token <- function(frame_index, frame_label = NULL) {
  if (is_null(frame_label) || !nzchar(frame_label)) {
    paste0("frame ", frame_index)
  } else {
    paste0("frame ", frame_index, " \"", frame_label, "\"")
  }
}

#' The base contract every `stages` argument shares
#'
#' Shared by `execute()`, `validate_frame()`, `joint_expectation()` and
#' `frame_summary()`. Each function adds its own rules to the result.
#' Duplicates are rejected, not collapsed.
#' @param allowed The stage numbers this caller accepts.
#' @param what A plural noun phrase naming `allowed`, used verbatim.
#' @return The distinct stage numbers, sorted, as integers.
#' @noRd
normalize_stage_selector <- function(
  stages,
  allowed,
  what = "available stages",
  arg = "stages",
  call = caller_env()
) {
  refuse <- function(...) {
    abort_samplyr(
      c(...),
      class = "samplyr_error_stage_selector",
      call = call
    )
  }

  if (!is.numeric(stages)) {
    refuse(
      "{.arg {arg}} must be a vector of stage numbers.",
      "x" = "Got {.cls {class(stages)[[1]]}}."
    )
  }
  if (length(stages) == 0L) {
    refuse(
      "{.arg {arg}} must name at least one stage.",
      "i" = "Omit {.arg {arg}} for all {what}."
    )
  }
  if (anyNA(stages)) {
    refuse("{.arg {arg}} must not contain missing values.")
  }
  if (!is_integerish_numeric(stages)) {
    bad <- stages[!is.finite(stages) | stages != trunc(stages)]
    refuse(
      "{.arg {arg}} must be whole, finite stage numbers.",
      "x" = "Got {.val {if (length(bad)) bad else stages}}."
    )
  }
  stages <- as.integer(round(stages))

  duplicated_stages <- unique(stages[duplicated(stages)])
  if (length(duplicated_stages) > 0) {
    refuse(
      "{.arg {arg}} must name each stage once.",
      "x" = "Repeated: {.val {duplicated_stages}}."
    )
  }

  outside <- setdiff(stages, allowed)
  if (length(outside) > 0) {
    refuse(
      "{.arg {arg}} must name only {what}.",
      "x" = "Not {what}: {.val {outside}}.",
      "i" = "Available: {.val {allowed}}."
    )
  }

  sort(stages)
}

#' Resolve the stages a call executes
#' @noRd
resolve_execute_stages <- function(
  design,
  stages,
  executed = NULL,
  call = caller_env()
) {
  n_stages <- length(design$stages)
  continuation <- !is_null(executed)

  if (is_null(stages)) {
    if (!continuation) {
      return(seq_len(n_stages))
    }
    remaining <- setdiff(seq_len(n_stages), executed)
    if (length(remaining) == 0) {
      abort_samplyr(
        "Every stage of the design is already executed.",
        call = call,
        class = "samplyr_error_stage_selector"
      )
    }
    return(remaining)
  }

  stages <- normalize_stage_selector(
    stages,
    seq_len(n_stages),
    what = "stages of this design",
    call = call
  )

  if (continuation) {
    already_done <- intersect(stages, executed)
    if (length(already_done) > 0) {
      abort_samplyr(
        c(
          "{.arg stages} must name stages that are not yet executed.",
          "x" = "Stage{?s} {already_done} {?is/are} already executed."
        ),
        call = call,
        class = "samplyr_error_stage_selector"
      )
    }
    next_expected <- max(executed) + 1L
    if (stages[1] != next_expected) {
      executed_str <- paste(executed, collapse = ", ")
      abort_samplyr(
        c(
          "{.arg stages} must continue from stage {next_expected}.",
          "i" = "Executed stages: {executed_str}. The next stage is
                 {next_expected}."
        ),
        call = call,
        class = "samplyr_error_stage_selector"
      )
    }
  } else if (stages[1] != 1L) {
    abort_samplyr(
      c(
        "{.arg stages} must start at stage 1 when executing from a design.",
        "i" = "To continue a sample, pass the {.cls tbl_sample} in place of
               the design."
      ),
      call = call,
      class = "samplyr_error_stage_selector"
    )
  }

  expected <- seq.int(stages[1], stages[length(stages)])
  if (!identical(stages, expected)) {
    abort_samplyr(
      "{.arg stages} must be consecutive stages, without gaps.",
      call = call,
      class = "samplyr_error_stage_selector"
    )
  }
  stages
}

#' Stop with an error for a continuation whose single frame has no stage
#'
#' With two or more stages left, one frame is a register for the next stage
#' or a shared hierarchy. A guess can select from the wrong register, so the
#' caller must specify which.
#' @noRd
check_continuation_ambiguity <- function(
  design,
  remaining,
  n_frames,
  call = caller_env()
) {
  if (length(remaining) < 2L || n_frames != 1L) {
    return(invisible(NULL))
  }
  next_stage <- remaining[1]
  span <- paste0(remaining[1], ":", remaining[length(remaining)])
  abort_samplyr(
    c(
      "{.arg stages} is required when {length(remaining)} stages remain and
       one frame is given.",
      "x" = "With one frame, {.fn execute} cannot determine whether it is the
             register of {stage_token(design, next_stage)} or a frame of every
             remaining stage.",
      "i" = "Use {.code stages = {next_stage}} for a register covering only
             {stage_token(design, next_stage)}.",
      "i" = "Use {.code stages = {span}} for one frame that already contains
             every remaining stage."
    ),
    class = "samplyr_error_ambiguous_continuation",
    call = call
  )
}

#' Require a parent identity on any stage within which another stage is
#' sampled
#'
#' Without `cluster_by()`, the child frame would extend to the entire stratum
#' without a message.
#' @noRd
check_stage_parent_identity <- function(
  design,
  stages,
  executed = NULL,
  call = caller_env()
) {
  parents <- stages[-length(stages)]

  # Continuation keeps the prior stage's frame requirement.
  if (!is_null(executed) && length(executed) > 0) {
    parents <- c(max(executed), parents)
  }

  for (stage_idx in parents) {
    if (!is_null(design$stages[[stage_idx]]$clusters)) {
      next
    }
    child <- min(stages[stages > stage_idx])
    abort_samplyr(
      c(
        "{stage_token(design, stage_idx)} requires {.fn cluster_by}, so that
         units of {stage_token(design, child)} are selected within its
         selected units.",
        "x" = "Elements are selected at {stage_token(design, stage_idx)}, so
               no unit identifier links {stage_token(design, child)} to them.",
        "i" = "Add {.code cluster_by(<unit id>)} to
               {stage_token(design, stage_idx)}.",
        "i" = "To subsample the selected elements, execute
               {stage_token(design, stage_idx)} alone and execute a new design
               on the result, which records a second phase."
      ),
      class = "samplyr_error_stage_parent_id",
      call = call
    )
  }
  invisible(NULL)
}

#' Keep phase linkage in the first frame position
#'
#' A `tbl_sample` is the previous phase of the entire execution. Later
#' positions are stage registers.
#' @noRd
check_phase_frame_position <- function(frames, labels, call = caller_env()) {
  if (length(frames) < 2L) {
    return(invisible(NULL))
  }
  for (i in seq_along(frames)[-1]) {
    if (!is_tbl_sample(frames[[i]])) {
      next
    }
    abort_samplyr(
      c(
        "Only the first frame can be a {.cls tbl_sample}, and
         {frame_token(i, labels[i])} is one.",
        "x" = "A {.cls tbl_sample} frame is the previous phase of the whole
               execution, not the register of one stage.",
        "i" = "For a later stage, pass a data frame of the units of that
               stage.",
        "i" = "For a new phase, pass the previous sample as the first frame."
      ),
      class = "samplyr_error_phase_frame_position",
      call = call
    )
  }
  invisible(NULL)
}

#' Match supplied frames to the stages of one call
#' @param frames The captured `...`, in order.
#' @param stages The stage indices this call executes, already resolved.
#' @param executed Stages already executed, or `NULL` for a design start.
#' @param draws Whether the call draws, or reads the frames without drawing.
#' @return One entry per executed stage.
#' @noRd
build_frame_schedule <- function(
  design,
  frames,
  stages,
  executed = NULL,
  draws = TRUE,
  call = caller_env()
) {
  n_frames <- length(frames)
  n_stages <- length(stages)
  labels <- names(frames) %||% rep("", n_frames)

  if (n_frames != 1L && n_frames != n_stages) {
    stage_names <- paste(
      vapply(
        stages,
        function(i) stage_token(design, i),
        character(1)
      ),
      collapse = ", "
    )
    abort_samplyr(
      if (draws) {
        c(
          "The number of frames must be one or the number of stages.",
          "x" = "This call executes {n_stages} stage{?s}, and {n_frames}
                 frame{?s} {cli::qty(n_frames)}{?was/were} given.",
          "i" = "Give one frame that contains every stage, or one frame per
                 stage.",
          "i" = "Stages executed: {stage_names}."
        )
      } else {
        c(
          "The number of frames must be one or the number of stages.",
          "x" = "This call reads {n_stages} stage{?s} without selection, and
                 {n_frames} frame{?s} {cli::qty(n_frames)}{?was/were} given.",
          "i" = "Give one frame that contains every stage, or one frame per
                 stage.",
          "i" = "Stages read: {stage_names}."
        )
      },
      class = "samplyr_error_frame_count",
      call = call
    )
  }

  # This records scheduling only. cluster_by() defines the sampling unit.
  mode <- if (n_frames > 1L) {
    "separate_frames"
  } else if (n_stages > 1L) {
    "shared_frame"
  } else {
    "single_frame"
  }

  entries <- vector("list", n_stages)
  for (i in seq_len(n_stages)) {
    frame_index <- if (n_frames == 1L) 1L else i
    label <- labels[frame_index]
    entries[[i]] <- list(
      stage = stages[i],
      stage_label = design$stages[[stages[i]]]$label,
      frame_index = frame_index,
      frame_label = if (nzchar(label)) label else NULL,
      frame = frames[[frame_index]],
      frame_mode = mode
    )
  }

  structure(
    list(
      stages = stages,
      entries = entries,
      frame_mode = mode,
      n_supplied = n_frames
    ),
    class = "samplyr_frame_schedule"
  )
}

#' Every frame column read for the selection of a stage
#'
#' Shared by preflight and stage validation. A column omitted here is found
#' missing only after earlier stages have drawn.
#' @noRd
stage_required_vars <- function(stage_spec) {
  draw_spec <- stage_spec$draw_spec
  role <- function(vars, label) {
    if (length(vars) == 0) {
      return(character(0))
    }
    stats::setNames(vars, rep(label, length(vars)))
  }
  # Names let diagnostics state each required column's role.
  vars <- c(
    role(stage_spec$strata$vars, "stratification"),
    role(stage_spec$strata$variance_strata, "variance strata"),
    role(stage_spec$clusters$vars, "cluster"),
    role(draw_spec$mos, "MOS"),
    role(draw_spec$prn, "PRN"),
    role(draw_spec$aux, "auxiliary"),
    role(draw_spec$bounds, "bound"),
    role(draw_spec$spread, "spread"),
    role(extract_control_vars(draw_spec$control), "control")
  )
  vars[!duplicated(vars)]
}

#' Describe columns by their role at their stage
#' @noRd
role_bullets <- function(vars) {
  roles <- names(vars) %||% rep("", length(vars))
  vapply(
    seq_along(vars),
    function(i) {
      line <- if (nzchar(roles[[i]])) {
        cli::format_inline("{.field {vars[[i]]}} is the {roles[[i]]} variable.")
      } else {
        cli::format_inline("{.field {vars[[i]]}} is required.")
      }
      cli_literal(line)
    },
    character(1)
  )
}

#' Check every frame for the columns required at its stage, before sampling
#'
#' Checks presence only, before any random number is used at stage 1. Values
#' are
#' validated at the stage, where the linked frame is known.
#' @noRd
check_scheduled_frame_vars <- function(design, entries, call = caller_env()) {
  for (entry in entries) {
    frame <- entry$frame
    if (!is.data.frame(frame)) {
      next
    }
    stage_idx <- entry$stage
    stage_spec <- design$stages[[stage_idx]]
    # Preflight the phase frame after generated columns are stripped, with
    # the row positions and hit numbers of the new phase.
    available <- setdiff(names(frame), samplyr_internal_cols(frame))
    if (is_tbl_sample(frame)) {
      available <- c(
        available,
        phase_row_column(frame),
        phase_draw_columns(frame)
      )
    }

    ancestry <- collect_ancestor_cluster_vars(design, stage_idx)
    missing_ancestry <- setdiff(ancestry, available)
    if (length(missing_ancestry) > 0) {
      abort_samplyr(
        c(
          "{frame_token(entry$frame_index, entry$frame_label)}, used for
           {stage_token(design, stage_idx)}, must contain
           {.field {missing_ancestry}}.",
          "x" = "A stage is linked to the units selected above it by the
                 identifiers of every stage above: {.field {ancestry}}.",
          "i" = "Add the missing identifiers to the frame."
        ),
        class = "samplyr_error_frame_missing_ancestry",
        stage = stage_idx,
        call = call
      )
    }

    required <- stage_required_vars(stage_spec)
    # Strata of completed stages may be copied from the earlier design.
    carried <- prior_design_carry_vars(design, stage_idx)
    required <- required[!required %in% carried]
    missing <- required[!required %in% available]
    if (length(missing) > 0) {
      abort_samplyr(
        c(
          "{frame_token(entry$frame_index, entry$frame_label)}, used for
           {stage_token(design, stage_idx)}, must contain
           {.field {missing}}.",
          stats::setNames(role_bullets(missing), rep("x", length(missing))),
          "i" = "The selection at {stage_token(design, stage_idx)} uses
                 {.field {unname(required)}}.",
          # `mos = v` names a column v. A name held in v needs the pronoun.
          if (
            any(
              names(missing) %in%
                c("MOS", "PRN", "auxiliary", "bound", "spread")
            )
          ) {
            c(
              "i" = "A column name stored in a variable is written
                     {.code .data[[v]]}, as in {.code mos = .data[[v]]}."
            )
          }
        ),
        class = "samplyr_error_frame_missing_vars",
        stage = stage_idx,
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Build and validate the schedule for one execution
#'
#' The single entry point. It is static and runs before any random draw.
#' @noRd
stage_frame_schedule <- function(
  design,
  frames,
  stages,
  executed = NULL,
  draws = TRUE,
  call = caller_env()
) {
  check_design_stage_constraints(design$stages, call = call)
  stages_supplied <- !is_null(stages)
  stages <- resolve_execute_stages(design, stages, executed, call = call)

  if (is_null(executed)) {
    check_phase_frame_position(
      frames,
      names(frames) %||% rep("", length(frames)),
      call = call
    )
  } else if (!stages_supplied) {
    check_continuation_ambiguity(design, stages, length(frames), call = call)
  }
  check_stage_parent_identity(design, stages, executed, call = call)

  schedule <- build_frame_schedule(
    design,
    frames,
    stages,
    executed,
    draws = draws,
    call = call
  )
  check_scheduled_frame_vars(design, schedule$entries, call = call)
  schedule
}

#' What a schedule recorded about the frames it was given
#'
#' The mapping, never the data, for the call that produced the sample. The
#' earlier calls of a chained sample have their own records in the receipt.
#' @noRd
schedule_record <- function(schedule) {
  labels <- rep(NA_character_, schedule$n_supplied)
  for (entry in schedule$entries) {
    if (!is_null(entry$frame_label)) {
      labels[entry$frame_index] <- entry$frame_label
    }
  }
  list(
    mode = schedule$frame_mode,
    n_supplied = as.integer(schedule$n_supplied),
    labels = if (all(is.na(labels))) NULL else labels,
    stages = as.integer(schedule$stages),
    stage_frame_index = vapply(
      schedule$entries,
      function(e) as.integer(e$frame_index),
      integer(1)
    )
  )
}

#' The frame record of a sample, or the one-frame default
#' @noRd
get_frame_schedule <- function(x) {
  if (!is_tbl_sample(x)) {
    return(NULL)
  }
  frame_record_or_default(
    attr(x, "metadata")$frame_schedule,
    get_stages_executed(x)
  )
}

#' The frame record of an executed sample, or the one-frame default
#'
#' Samples and receipts without the record used one frame.
#' @noRd
frame_record_or_default <- function(record, stages) {
  if (!is_null(record)) {
    return(record)
  }
  stages <- as.integer(stages)
  list(
    mode = if (length(stages) > 1L) "shared_frame" else "single_frame",
    n_supplied = 1L,
    labels = NULL,
    stages = stages,
    stage_frame_index = rep(1L, length(stages))
  )
}

#' Frames of a schedule, one per executed stage
#' @noRd
schedule_frames <- function(schedule) {
  lapply(schedule$entries, function(entry) entry$frame)
}

#' Replace the frames of a validated schedule, keeping its stage mapping
#' @noRd
schedule_swap_frames <- function(schedule, frames) {
  for (i in seq_along(schedule$entries)) {
    schedule$entries[[i]]$frame <- frames[[schedule$entries[[i]]$frame_index]]
  }
  schedule
}
