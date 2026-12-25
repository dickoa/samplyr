#' Replay an execution receipt
#'
#' @description
#' `replay_design()` executes a design again as its execution receipt
#' records, passing the stored `seed`, `stages`, `panels` and `reps` to
#' [execute()].
#'
#' @details
#' `replay_design()` reproduces the recorded execution from the inputs
#' given, not later edits of the sample: a column added to the sample after
#' execution is not in the replay. With the same frame and compatible
#' versions of the recorded methods, the replayed sample has the same
#' selected rows in the same order, the same weights and design columns,
#' and the same `.panel` and `.replicate` values.
#' `replay_design()` sets the random number generator recorded at
#' execution, then restores the generator of the session. It gives a
#' warning when the recorded versions of R or of the packages differ.
#'
#' When the design was written with a frame fingerprint, `frame` is
#' compared with it before the replay. A different frame can give another
#' sample, or fail the checks of [execute()], so by default
#' `replay_design()` stops with an error. Several frames are compared one by one, and an error
#' names the register by its position and recorded label. A wrong number
#' of frames is rejected. After the replay, the number of rows is compared
#' with the `n_selected` of the receipt.
#'
#' # Chained samples
#'
#' A `chained` sample, built by several calls of [execute()], is replayed
#' call by call, each with its own seed, stages and random number
#' generator. The first call and each continuation read the frames given
#' here, a new phase reads the phase replayed before it, and an occasion
#' reads its replayed master. An occasion of a [rotation_program()] is
#' rebuilt from the panels, visits and activation pools recorded in its
#' receipt, not from the schedule of the selection. A record whose panels
#' and pools contradict each other, and an occasion recorded under a
#' schedule other than that of its master, are rejected. Panels and
#' replicates of an earlier call are kept, not declared again. For a call
#' recorded with `replicate`, that replicate of the replayed stack is kept
#' before a finalized reserve or the next call, and a replicate that the
#' call did not draw is rejected. The fingerprints cover the frames of every
#' call, and the number of rows is checked after each call.
#'
#' A call executed without a seed is rejected, unless it used no random
#' numbers, as for a draw on permanent random numbers, which [execute()]
#' records. When a new phase was drawn from a sample modified after its
#' execution, the record starts at that phase, and its frame must be the
#' modified sample, as the `tbl_sample` it was.
#'
#' A chained receipt that does not record its earlier calls, such as for
#' a continuation of a modified sample, is rejected. The error has the
#' `seed` and `stages` of the final call as fields, and gives the steps to
#' follow. First rebuild the sample on which that call ran, by replaying
#' its own receipt, or keep it when it was modified, because no receipt
#' rebuilds a modified sample. Then run
#' `execute(earlier, frame, seed = seed, stages = stages)` for a
#' continuation, or `execute(design, earlier, seed = seed)` for a new
#' phase. This reproduces the sample with the same random number
#' generator, which the error names, because [execute()] called directly
#' does not set it.
#'
#' # Shared weights and collections
#'
#' For a sample with shared weights, `replay_design()` executes the source
#' design on `frame`, then applies the recorded transformation to `links`
#' and `targets`. These tables are not in the file, so the source sample and
#' the result are checked against the hashes recorded in the file. A source
#' sample that is not reproduced points to `frame`, and a result that is
#' not reproduced points to `links` or `targets`.
#'
#' A frame collection is replayed component by component, each on its
#' register, with `frame` a list named by component. Every component is
#' checked before any is replayed. The results are stacked with
#' [stack_frames()], so a register without the membership column, or whose
#' key is no longer unique, is reported as such. Samples with shared
#' weights and collections are accepted from a file and as objects.
#'
#' # Custom methods and panel records
#'
#' For a registered custom method, the receipt records a fingerprint of the
#' implementation: the formals and body of the registered `sample_fn` and
#' `joint_fn`. `replay_design()` stops with an error when the function
#' registered now is different, because the same registry metadata do not
#' imply the same selections. The fingerprint ignores formatting and
#' comments and does not cover the enclosing environment, so a function
#' that reads from its environment can change its behavior without
#' changing its fingerprint.
#'
#' A panel assignment record that names an algorithm or a schema version
#' unknown to this version of samplyr is rejected, and so is a record that
#' lacks a field required by its version or is not a set of named fields.
#' Such a record is neither replayed with the current rules nor repaired,
#' because the assignment stage determines the assignment units, and a
#' missing one filled in would give a different assignment.
#'
#' `vignette("serialization")` works through these cases with examples.
#'
#' @param x A `sampling_design` with an execution receipt, as returned by
#'   [read_design()] for a file written from a `tbl_sample`. A `tbl_sample`
#'   is also accepted, and is replayed from its own metadata, which checks
#'   reproducibility without writing a file.
#' @param frame The frame recorded in the receipt: a data frame for a call
#'   with one frame, or the list of stage frames in order for a call with
#'   one register per stage. For a sample built by several calls, give one
#'   element per call that read frames, in the form described for `frame`
#'   in [write_design()].
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param fingerprint What happens when `frame` differs from the
#'   fingerprint stored in the design file: `"error"`, the default,
#'   `"warn"`, `"inform"` or `"ignore"`.
#' @param links,targets The link table and the target register, for a
#'   sample with shared weights only. Both are required for such a sample
#'   and rejected for any other object, so a caller that expects shared
#'   weights never receives a sample without them. The result is checked
#'   against the integrity records of the file.
#'
#' @return The replayed `tbl_sample`, or the rebuilt `frame_stack` for a
#'   frame collection. When the receipt contains a frame digest, the replay
#'   records its own digest in the same mode (`"summary"` or `"full"`) and
#'   compares the pool sizes, the sample sizes, the expected sizes and the
#'   first-order values, as values by pool, values by unit or quantiles,
#'   within rounding. The selected units, and under `"full"` the units
#'   selected with certainty, must be identical, because a first-order value
#'   can reach one within any rounding tolerance. A difference gives a warning. The digest
#'   describes the last call, so it detects a change of the frame of that
#'   call written without its fingerprint, and a version of samplyr or of
#'   its dependencies that resolves the design differently. A change of the
#'   frame of an earlier call of a chain, such as the first phase of a
#'   two-phase sample, is detected only by the fingerprints written with
#'   `frame`. The comparison is skipped with `fingerprint = "ignore"` and
#'   after a difference of the frame has been reported.
#'
#' @examples
#' ## A sample with panels
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 11, panels = 4)
#'
#' path <- tempfile(fileext = ".json")
#' write_design(sample, path, frame = bfa_eas)
#'
#' replayed <- replay_design(read_design(path), bfa_eas)
#' identical(replayed$ea_id, sample$ea_id)
#' identical(replayed$.panel, sample$.panel)
#'
#' ## One register per stage, replayed from the same list
#' regions <- dplyr::distinct(bfa_eas, region)
#' two_stage <- sampling_design() |>
#'   add_stage(label = "Regions") |>
#'     cluster_by(region) |>
#'     draw(n = 3) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 5)
#'
#' registers <- execute(two_stage, regions, bfa_eas, seed = 4)
#' write_design(registers, path, frame = list(regions, bfa_eas))
#' identical(
#'   replay_design(read_design(path), list(regions, bfa_eas))$ea_id,
#'   registers$ea_id
#' )
#'
#' ## A second phase, replayed from the frame of the first phase
#' phase1 <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 7)
#' phase2 <- sampling_design() |>
#'   stratify_by(urban_rural) |>
#'   draw(n = 60) |>
#'   execute(phase1, seed = 8)
#' write_design(phase2, path, frame = bfa_eas)
#' identical(replay_design(read_design(path), bfa_eas)$ea_id, phase2$ea_id)
#'
#' unlink(path)
#'
#' @seealso [write_design()] and [read_design()] for the receipt
#'   files, [validate_frame()] to check a frame against a design before
#'   execution.
#' @family serialization
#' @export
replay_design <- function(
  x,
  frame,
  ...,
  fingerprint = c("error", "warn", "inform", "ignore"),
  links = NULL,
  targets = NULL
) {
  check_keyword_args(enquos(...), c("fingerprint", "links", "targets"))
  fingerprint <- with_error_class(
    rlang::arg_match(fingerprint),
    "samplyr_error_replay_argument"
  )

  if (is_frame_stack(x) || is_frame_stack_design(x)) {
    check_replay_link_args(links, targets, "a frame collection")
    return(replay_frame_stack(x, frame, fingerprint))
  }
  if (is_shared_sample_design(x) || is_shared_weight_sample(x)) {
    return(replay_shared_sample(x, frame, fingerprint, links, targets))
  }
  check_replay_link_args(links, targets, "an ordinary sample or design")
  if (is_tbl_sample(x)) {
    x <- normalize_extracted_replicate(x)
    design <- get_design(x)
    receipt <- encode_execution(x)
    final <- occasion_draw_final_call(x)
    frame_record <- if (is_null(final)) {
      get_frame_schedule(x)
    } else {
      frame_record_or_default(final$frame_schedule, final$stages)
    }
    frame_info <- NULL
    execution_environment <- final$execution_environment %||%
      attr(x, "metadata")$execution_environment
    recorded_digest <- read_frame_digest(x)
  } else if (is_sampling_design(x)) {
    design <- x
    receipt <- attr(x, "execution")
    frame_record <- frame_record_or_default(
      receipt$frames,
      as.integer(unlist(receipt$stages_executed))
    )
    frame_info <- attr(x, "frame_info")
    execution_environment <- attr(
      x,
      "design_tools"
    )$samplyr$execution$environment
    recorded_digest <- receipt$frame_digest
  } else {
    abort_samplyr(
      "{.arg x} must be a {.cls sampling_design} or a {.cls tbl_sample}",
      class = "samplyr_error_design_expected"
    )
  }

  if (is_null(receipt)) {
    abort_samplyr(
      c(
        "{.arg x} has no execution receipt.",
        "i" = "{.fn write_design} writes a receipt for an executed
               {.cls tbl_sample}, and {.fn read_design} reads it back."
      ),
      class = "samplyr_error_no_receipt"
    )
  }

  seed <- receipt$seed
  # A call that uses no random numbers requires no seed.
  if (is_null(seed) && !identical(receipt$random_stream, FALSE)) {
    abort_samplyr(
      c(
        "Each {.fn execute} call of the sample that uses random numbers
         must have a {.arg seed} for the sample to be reproduced.",
        "x" = "The last call was run without a seed.",
        "i" = "Run that call again with {.arg seed} before saving."
      ),
      class = "samplyr_error_receipt_no_seed"
    )
  }

  calls <- NULL
  if (isTRUE(receipt$chained) && !is_null(receipt[["earlier_calls"]])) {
    earlier <- if (is_tbl_sample(x)) {
      execution_chain(x)$calls
    } else {
      decode_execution_chain(receipt[["earlier_calls"]], design)
    }
    input_hash <- if (
      is_tbl_sample(x) &&
        length(earlier) == 0L &&
        identical(decode_chr(receipt$transition), "phase") &&
        is_tbl_sample(sample_prev_phase(x)$sample)
    ) {
      frame_content_hash(sample_prev_phase(x)$sample)
    }
    calls <- c(
      earlier,
      list(new_chain_call(
        transition = decode_chr(receipt$transition),
        seed = seed,
        random_stream = if (identical(receipt$random_stream, FALSE)) FALSE,
        stages = frame_record_or_default(
          frame_record,
          unlist(receipt$stages_executed)
        )$stages,
        n_selected = receipt$n_selected,
        reps = receipt$reps,
        replicate = receipt[["replicate"]],
        panels = receipt$panels,
        panel_assignment = receipt$panel_assignment,
        frames = frame_record_or_default(
          frame_record,
          unlist(receipt$stages_executed)
        ),
        occasion = receipt$occasion,
        settlement = receipt$settlement,
        disposition = receipt$disposition,
        rng = execution_environment$rng,
        design = design,
        input_hash = input_hash
      ))
    )
    check_chain_seeds(calls)
  } else if (isTRUE(receipt$chained)) {
    recipe <- chained_replay_recipe(
      seed,
      frame_record_or_default(
        frame_record,
        unlist(receipt$stages_executed)
      )$stages,
      execution_environment$rng,
      modified = isTRUE(receipt$earlier_modified)
    )
    abort_samplyr(
      c(
        "This sample was produced by several calls of {.fn execute}, a
         continuation of stages or several phases.",
        "i" = "The receipt does not record the earlier calls, so it cannot
               reproduce the sample alone. Follow these steps.",
        recipe$bullets
      ),
      class = "samplyr_error_receipt_chained",
      seed = recipe$seed,
      stages = recipe$stages
    )
  }

  check_custom_methods_match_record(design, strict = TRUE)
  for (cl in calls) {
    check_custom_methods_match_record(cl$design, strict = TRUE)
  }
  check_replay_environment(execution_environment)

  chain_frames <- NULL
  frames <- if (is_null(calls)) {
    normalize_replay_frames(frame_record, frame)
  } else {
    chain_frames <- flatten_chain_frames(
      frame,
      chain_frame_counts(calls)
    )$frames
    as_frame_list(chain_frames)
  }
  check_start_frames(frames, calls)

  # A frame already reported as different explains any digest difference.
  check_digest <- !identical(fingerprint, "ignore")
  if (!identical(fingerprint, "ignore")) {
    diffs <- fingerprint_diffs(frame_info, frames)
    if (length(diffs) > 0) {
      check_digest <- FALSE
      msg <- c(
        "{.arg frame} differs from the
         {cli::qty(length(frames))}frame{?s} recorded with the design:",
        setNames(cli_literal(diffs), rep("*", length(diffs))),
        "i" = "The replay yields a valid sample from this frame, but
               not the recorded one."
      )
      if (identical(fingerprint, "error")) {
        abort_samplyr(
          msg,
          class = "samplyr_error_replay_frame_mismatch"
        )
      } else if (identical(fingerprint, "warn")) {
        warn_samplyr(msg, class = "samplyr_warning_replay_frame_mismatch")
      } else {
        inform_samplyr(msg, class = "samplyr_message_replay_frame_mismatch")
      }
    }
  }

  # Capture what the recording captured, so the two digests compare in full.
  digest_mode <- recorded_digest$privacy$mode
  if (
    !(is.character(digest_mode) &&
      length(digest_mode) == 1L &&
      digest_mode %in% c("summary", "full"))
  ) {
    digest_mode <- "summary"
  }

  if (!is_null(calls)) {
    result <- replay_execution_chain(
      calls,
      chain_frames,
      frame_digest = digest_mode,
      fingerprint = fingerprint
    )
    if (check_digest) {
      check_replay_digest(recorded_digest, read_frame_digest(result))
    }
    return(result)
  }

  stages <- as.integer(unlist(receipt$stages_executed))
  if (length(stages) == 0) {
    stages <- NULL
  }
  reps <- if (!is_null(receipt$reps)) as.integer(receipt$reps) else NULL
  # Validate the assignment law before decoding replay arguments.
  record <- prepare_receipt_record(receipt$panel_assignment, "A replay")
  # Replay scheduled masters from their full schedule.
  panels <- decode_panel_argument(receipt, record)
  # Preserve the scheduled small-pool policy.
  small_pool <- decode_small_pool_argument(record, panels)
  # The assignment stage identifies panel units.
  panel_stage <- decode_panel_stage_argument(record)

  result <- with_replay_rng(
    execution_environment$rng,
    execute(
      design,
      frames,
      stages = stages,
      seed = if (!is_null(seed)) as.integer(seed),
      panels = panels,
      panel_stage = panel_stage,
      small_pool = small_pool,
      reps = reps,
      frame_digest = digest_mode
    )
  )
  result <- replay_extract_replicate(result, receipt[["replicate"]], reps)
  result <- replay_reserve_settlement(result, receipt$settlement)
  result <- replay_disposition(result, receipt$disposition)

  n_recorded <- receipt$n_selected
  if (!is_null(n_recorded) && nrow(result) != as.integer(n_recorded)) {
    warn_samplyr(
      c(
        "The replayed sample has {nrow(result)} row{?s}; the receipt
       recorded {n_recorded}.",
        "i" = "The frame is probably not the frame of the execution, or the
               receipt was edited."
      ),
      class = "samplyr_warning_replay_rows"
    )
  }
  if (check_digest) {
    check_replay_digest(recorded_digest, read_frame_digest(result))
  }

  result
}

#' Compare a replayed sample's frame digest with the recorded one
#'
#' The digest records each pool's size, target, expected and realized sample
#' size and `chance`, and either the `chance` of every unit or its quantiles per
#' pool, so the comparison detects any change in what was drawn or how,
#' regardless of the cause. The replay records its digest in the recorded mode,
#' so that the unit values of a full digest are compared too. For a design saved
#' without its frame it is also the only check that the frame is the recorded
#' one. Nothing is compared when either side has no complete digest, as with
#' `frame_digest = "none"`, under `fingerprint = "ignore"`, or once a frame
#' difference has been reported.
#' @noRd
check_replay_digest <- function(recorded, replayed) {
  complete <- function(d) !is_null(d) && identical(d$status, "complete")
  if (!complete(recorded) || !complete(replayed)) {
    return(invisible(NULL))
  }
  same <- function(a, b) {
    isTRUE(all.equal(
      as.numeric(a),
      as.numeric(b),
      tolerance = 1e-9,
      check.attributes = FALSE
    ))
  }
  diffs <- character()
  if (length(recorded$stages) != length(replayed$stages)) {
    diffs <- cli::format_inline(
      "{length(recorded$stages)} stage record{?s} at execution,
       {length(replayed$stages)} in the replay"
    )
  }
  fields <- c("N", "n_target", "n_expected", "n_realized", "chance")
  for (k in seq_len(min(length(recorded$stages), length(replayed$stages)))) {
    a <- recorded$stages[[k]]
    b <- replayed$stages[[k]]
    if (NROW(a$pools) != NROW(b$pools)) {
      diffs <- c(
        diffs,
        cli::format_inline(
          "stage {k}: {NROW(a$pools)} pool{?s} at execution,
         {NROW(b$pools)} in the replay"
        )
      )
      next
    }
    for (field in intersect(
      fields,
      intersect(names(a$pools), names(b$pools))
    )) {
      if (!same(a$pools[[field]], b$pools[[field]])) {
        diffs <- c(diffs, cli::format_inline("stage {k}: {.field {field}}"))
      }
    }
    if (
      !is_null(a$units$chance) &&
        !is_null(b$units$chance) &&
        !same(a$units$chance, b$units$chance)
    ) {
      diffs <- c(diffs, cli::format_inline("stage {k}: unit-level values"))
    }
    # A `chance` can reach one within any tolerance, so these are compared
    # exactly.
    if (
      !is_null(a$units$is_certainty) &&
        !is_null(b$units$is_certainty) &&
        !identical(
          as.logical(a$units$is_certainty),
          as.logical(b$units$is_certainty)
        )
    ) {
      diffs <- c(diffs, cli::format_inline("stage {k}: certainty units"))
    }
    if (!same_digest_selection(a$selected, b$selected)) {
      diffs <- c(diffs, cli::format_inline("stage {k}: selected units"))
    }
    # A summary digest keeps quantiles of `chance` per pool instead of units.
    qa <- a$chance_distribution
    qb <- b$chance_distribution
    if (
      !is_null(qa) &&
        !is_null(qb) &&
        (NROW(qa) != NROW(qb) ||
          !same(qa$chance, qb$chance) ||
          !same(qa$n_units, qb$n_units))
    ) {
      diffs <- c(
        diffs,
        cli::format_inline("stage {k}: distribution of first-order values")
      )
    }
  }
  if (length(diffs) > 0) {
    warn_samplyr(
      c(
        "The replay does not match the digest recorded at execution:",
        setNames(cli_literal(diffs), rep("*", length(diffs))),
        "i" = "The replay used other pool sizes or probabilities. Either
             the frame differs, or this version of samplyr or its
             dependencies resolves the design differently from the one that
             recorded it."
      ),
      class = "samplyr_warning_replay_digest"
    )
  }
  invisible(NULL)
}

#' Whether two digests record the same units selected
#'
#' Each selection is a pool, a unit within it and an occurrence, and a
#' replicate where the sample has them, compared as sets. Either side
#' without a record of its selection compares equal.
#' @noRd
same_digest_selection <- function(a, b) {
  if (is_null(a) || is_null(b)) {
    return(TRUE)
  }
  cols <- intersect(
    c("replicate", "pool_id", "unit_id", "occurrence", "key"),
    intersect(names(a), names(b))
  )
  if (length(cols) == 0L || NROW(a) != NROW(b)) {
    return(NROW(a) == NROW(b))
  }
  key <- function(d) {
    sort(do.call(paste, c(lapply(d[cols], as.character), sep = "\r")))
  }
  identical(key(a), key(b))
}

#' Require the replay to supply the frames of the recorded call
#'
#' A receipt from separately supplied registers cannot be replayed against
#' one frame, because every stage would be drawn from it and other units
#' selected. The count is checked before any fingerprint, so the error
#' reports a wrong number of frames rather than a content difference in each.
#' @noRd
normalize_replay_frames <- function(record, frame, call = caller_env()) {
  frames <- as_frame_list(frame, call = call)
  if (length(frames) == record$n_supplied) {
    return(frames)
  }
  abort_samplyr(
    c(
      "The receipt records {record$n_supplied} supplied frame{?s};
       {length(frames)} {?was/were} given.",
      "x" = "Frames are matched to stages by position, so the replay requires
             the same frames in the same order.",
      if (identical(record$mode, "separate_frames")) {
        c(
          "i" = "This sample was drawn from one register per stage:
               {.code replay_design(x, list(<frame 1>, ...))}."
        )
      } else {
        c(
          "i" = "This sample was drawn from one frame covering every stage."
        )
      }
    ),
    class = "samplyr_error_replay_frame_count",
    call = call
  )
}

#' Warn when implementation versions differ from the execution receipt.
#' @noRd
check_replay_environment <- function(recorded, call = caller_env()) {
  if (is_null(recorded)) {
    return(invisible(NULL))
  }
  current <- capture_execution_environment()
  pairs <- list(
    R = c(recorded$language$version, current$language$version),
    samplyr = c(recorded$packages$samplyr, current$packages$samplyr),
    sondage = c(recorded$packages$sondage, current$packages$sondage),
    svyplan = c(recorded$packages$svyplan, current$packages$svyplan)
  )
  differences <- character()
  for (label in names(pairs)) {
    pair <- decode_chr(pairs[[label]])
    if (length(pair) == 2 && !identical(pair[[1]], pair[[2]])) {
      differences <- c(
        differences,
        sprintf(
          "%s: recorded %s, current %s",
          label,
          pair[[1]],
          pair[[2]]
        )
      )
    }
  }
  if (length(differences) > 0) {
    warn_samplyr(
      c(
        "The replay environment differs from the recorded execution:",
        setNames(
          cli_literal(differences),
          rep("*", length(differences))
        ),
        "i" = "The replay runs, but an identical sample is not guaranteed."
      ),
      call = call,
      class = "samplyr_warning_replay_environment"
    )
  }
  invisible(recorded)
}

#' Stop with an error for link arguments where they do not apply
#'
#' If they were accepted and ignored, a user could replay an ordinary sample
#' assuming that a transformation was applied again, and get an
#' untransformed result that looks like the one requested.
#' @noRd
check_replay_link_args <- function(
  links,
  targets,
  subject,
  call = caller_env()
) {
  given <- c("links", "targets")[c(!is_null(links), !is_null(targets))]
  if (length(given) == 0) {
    return(invisible(NULL))
  }
  # Each bullet needs its own `qty()` context.
  abort_samplyr(
    c(
      "{cli::qty(length(given))}{.arg {given}} {?is/are} not used when
       replaying {subject}.",
      "i" = "{cli::qty(length(given))}{?It describes/They describe} a
             {.fn share_weights} transformation, and this object has
             none."
    ),
    class = "samplyr_error_replay_argument",
    call = call
  )
}

#' Replay a shared-weight sample from its source and its recorded call
#'
#' Two steps and two checkpoints. The source selection is re-executed against
#' `frame` and checked against the integrity the transformation recorded for
#' it, so a register that has changed is reported as that. Then the
#' transformation is re-applied to the supplied links and targets and the
#' result is checked against its own recorded integrity, which is what catches
#' a link table or a target register that is not the one used originally.
#'
#' It calls `share_weights()` again rather than replaying the stored
#' operator. The operator addresses rows by position, so replaying it would
#' assume that the supplied tables match a layout that was never checked.
#' Calling the function again applies every rule of the first call to the
#' inputs.
#' @noRd
replay_shared_sample <- function(
  x,
  frame,
  fingerprint,
  links,
  targets,
  call = caller_env()
) {
  spec <- if (is_shared_sample_design(x)) {
    attr(x, "transformation")
  } else {
    record <- attr(x, "metadata")$weight_share
    check_weight_share_record_writable(record, "replay_design", call = call)
    c(
      record$call[c("by", "to", "within", "multiplicity", "target_scope")],
      record[c("source_integrity", "result_integrity")]
    )
  }
  if (is_null(links) || is_null(targets)) {
    abort_samplyr(
      c(
        "{.arg links} and {.arg targets} must both be given to replay a
         shared-weight sample.",
        "i" = "The file records the source sample and the arguments of the
               transformation. The link table and the target register are
               given here, as {.arg frame} is, so that neither is written in
               the file.",
        "i" = "Give the tables from which the transformation was built. The
               result is checked against the integrity records of the
               file."
      ),
      class = "samplyr_error_replay_argument",
      call = call
    )
  }

  source_design <- if (is_shared_sample_design(x)) {
    # Strip the collection class before ordinary replay.
    structure(x, class = setdiff(class(x), "shared_sample_design"))
  } else {
    attr(x, "metadata")$weight_share$source_sample
  }
  source_sample <- replay_design(
    source_design,
    frame,
    fingerprint = fingerprint
  )
  check_replayed_integrity(
    verify_sample_integrity(source_sample, spec$source_integrity),
    spec$source_integrity,
    "source",
    call = call
  )

  result <- rlang::inject(share_weights(
    source_sample,
    targets = targets,
    links = links,
    by = spec$by,
    to = spec$to,
    within = !!decode_within_marker(spec$within),
    multiplicity = !!decode_multiplicity_marker(spec$multiplicity),
    target_scope = spec$target_scope
  ))
  check_replayed_integrity(
    verify_sample_integrity(result, spec$result_integrity),
    spec$result_integrity,
    "result",
    call = call
  )
  result
}

#' The `within` and `multiplicity` markers, rebuilt as expressions
#'
#' `share_weights()` takes these as a bare column and as a marker call, so
#' they go back as the expressions they were written as rather than as the
#' strings they are stored as.
#' @noRd
decode_within_marker <- function(within) {
  rlang::local_error_call(caller_env())
  switch(
    within$mode,
    singleton = NULL,
    cluster = rlang::sym(within$col),
    extended = rlang::call2("extend_links", rlang::sym(within$col)),
    abort_samplyr(
      "Unknown {.arg within} mode {.val {within$mode}}",
      class = "samplyr_error_design_file_malformed"
    )
  )
}

#' @noRd
decode_multiplicity_marker <- function(multiplicity) {
  rlang::local_error_call(caller_env())
  switch(
    multiplicity$mode,
    supplied = rlang::sym(multiplicity$col),
    complete_links = rlang::call2("complete_links"),
    weighted_links = rlang::call2(
      "weighted_links",
      rlang::sym(multiplicity$col),
      total = rlang::sym(multiplicity$total_col)
    ),
    # Decode the legacy stored mode to `complete_links()`.
    complete_weighted_links = rlang::call2(
      "weighted_links",
      rlang::sym(multiplicity$col),
      total = rlang::call2("complete_links")
    ),
    abort_samplyr(
      "Unknown {.arg multiplicity} mode {.val {multiplicity$mode}}",
      class = "samplyr_error_design_file_malformed"
    )
  )
}

#' Report a replay that did not reproduce what the file recorded
#'
#' Two call sites with different causes, so the message names which stage
#' disagreed. A source mismatch means the register is not the one selected
#' from. A result mismatch means the links or the targets are not the ones
#' the transformation was built from.
#' @noRd
check_replayed_integrity <- function(
  verdict,
  recorded,
  stage,
  call = caller_env()
) {
  if (is_null(recorded) || identical(verdict, "ok")) {
    return(invisible(NULL))
  }
  bullets <- if (identical(stage, "source")) {
    c(
      "x" = "The replayed selection is not the one the transformation was
             built from.",
      "i" = "{.arg frame} is not the register the source sample was drawn
             from, or it has changed since."
    )
  } else {
    c(
      "x" = "The transformation replayed, but not to the sample the file
             records.",
      "i" = "{.arg links} or {.arg targets} is not the table the
             transformation was built from. The selection itself matched."
    )
  }
  abort_samplyr(
    c(
      "The replay of this sample with shared weights did not reproduce it.",
      bullets
    ),
    class = "samplyr_error_replay_weight_share_mismatch",
    call = call
  )
}

#' Replay every component of a collection and stack the results
#'
#' Accepts both kinds: a collection read back from a file, and one in memory,
#' for the same reason that `replay_design()` accepts both a restored design
#' and an executed sample.
#'
#' The collection is rebuilt through `stack_frames()` rather than by
#' restoring the attributes directly, so every structural rule of a first
#' call applies to a replay: a register that no longer has the membership
#' column, or whose key is no longer unique, is reported as such rather than
#' returned as a collection that no other function accepts.
#' @noRd
replay_frame_stack <- function(x, frame, fingerprint, call = caller_env()) {
  # Validate collection inputs before replaying components.
  check_overlap_spec_portable(attr(x, "overlaps"), "replay_design", call = call)
  names_x <- names(x)
  frames <- frame_stack_component_frames(
    frame,
    names_x,
    "replay_design",
    required = TRUE,
    call = call
  )
  # Gate every component before any selection runs.
  if (is_frame_stack(x)) {
    for (nm in names_x) {
      check_weight_contract_serialize(x[[nm]], "replay_design", call = call)
    }
  }
  components <- lapply(names_x, function(nm) {
    replay_design(x[[nm]], frames[[nm]], fingerprint = fingerprint)
  })
  names(components) <- names_x

  # Restore a stored key as the bare column, or c() of them, it was given.
  rlang::inject(stack_frames(
    !!!components,
    membership = attr(x, "membership"),
    key = !!frame_key_expr(attr(x, "key")),
    overlaps = attr(x, "overlaps")
  ))
}

#' Replay every call of a chained receipt in order
#'
#' Each call is run again with its own seed, stages and RNG kind, on its
#' original input: the caller's frames for the first call, for each continuation
#' and for each occasion's draw of later stages, the replayed earlier phase for
#' a new phase, the replayed master for an occasion. Arguments a call inherited
#' rather than declared are not passed again, because execute() rejects them:
#' panels on a sample that already has an assignment, and replicates on a
#' replicated input.
#' @noRd
replay_execution_chain <- function(
  calls,
  frames,
  frame_digest = "summary",
  fingerprint = "error",
  call = caller_env()
) {
  # Every call's record is read before any replay, an occasion's too,
  # although the record of its master is read when the occasion is replayed.
  for (cl in calls) {
    prepare_receipt_record(cl$panel_assignment, "A replay", call = call)
  }
  counts <- chain_frame_counts(calls)
  offsets <- cumsum(c(0L, counts))
  result <- NULL
  n <- length(calls)
  for (k in seq_len(n)) {
    cl <- calls[[k]]
    own_frames <- NULL
    slot <- match(as.character(k), names(counts))
    if (!is.na(slot)) {
      own_frames <- frames[offsets[slot] + seq_len(counts[[slot]])]
    }
    if (
      identical(cl$transition, "occasion") &&
        !is_null(cl$occasion$selection)
    ) {
      result <- replay_program_occasion(result, cl$occasion, call = call)
    } else if (identical(cl$transition, "occasion")) {
      check_recorded_occasion_schedule(result, cl$occasion, call = call)
      at <- recorded_occasions(result, cl$occasion$occasion)
      result <- execute(result, period = at$period, subround = at$subround)
      check_recorded_occasion_panels(result, cl$occasion, call = call)
    } else if (identical(cl$transition, "occasion_draw")) {
      # A draw at an occasion records no schedule digest, and is never one of
      # a program's, since a program accepts only complete selections.
      at <- recorded_occasions(result, cl$occasion$occasion)
      result <- with_replay_rng(
        cl$rng,
        execute(
          result,
          own_frames,
          period = at$period,
          subround = at$subround,
          stages = cl$stages,
          seed = cl$seed
        ),
        call = call
      )
    } else {
      input <- switch(
        cl$transition,
        start = NULL,
        continuation = result,
        phase = if (k == 1L) own_frames[[1]] else result
      )
      # The frames after the earlier sample are the registers of a phase.
      registers <- if (k == 1L) own_frames[-1L] else own_frames
      if (identical(cl$transition, "phase") && !is_tbl_sample(input)) {
        abort_samplyr(
          c(
            "The first recorded call drew a new phase from an earlier
             sample, which was modified or reordered before that phase was
             drawn.",
            "i" = "Give that earlier sample as the frame, as the {.cls tbl_sample}
                   from which the phase was drawn."
          ),
          class = "samplyr_error_replay_phase_frame",
          call = call
        )
      }
      if (
        k == 1L &&
          identical(cl$transition, "phase") &&
          !is_null(cl$input_hash) &&
          !identical(fingerprint, "ignore") &&
          !identical(frame_content_hash(input), cl$input_hash)
      ) {
        msg <- c(
          "The supplied {.arg frame} differs from the earlier-phase sample
           recorded with the design.",
          "*" = "Row values or row order differ from the sample this phase
                 was drawn from.",
          "i" = "The replay yields a valid sample from this frame, but
                 not the recorded one."
        )
        if (identical(fingerprint, "error")) {
          abort_samplyr(
            msg,
            class = "samplyr_error_replay_frame_mismatch",
            call = call
          )
        } else if (identical(fingerprint, "warn")) {
          warn_samplyr(msg, class = "samplyr_warning_replay_frame_mismatch")
        } else {
          inform_samplyr(msg, class = "samplyr_message_replay_frame_mismatch")
        }
      }
      record <- prepare_receipt_record(cl$panel_assignment, "A replay")
      panels <- decode_panel_argument(cl, record)
      small_pool <- decode_small_pool_argument(record, panels)
      panel_stage <- decode_panel_stage_argument(record)
      inherited_panels <- identical(cl$transition, "continuation") &&
        !is_null(sample_panel_record(input))
      if (inherited_panels) {
        panels <- small_pool <- panel_stage <- NULL
      }
      reps <- cl$reps
      if (is_tbl_sample(input) && has_multiple_replicates(input)) {
        reps <- NULL
      }
      run <- function(.data, frame) {
        execute(
          .data,
          frame,
          stages = cl$stages,
          seed = cl$seed,
          panels = panels,
          panel_stage = panel_stage,
          small_pool = small_pool,
          reps = reps,
          frame_digest = frame_digest
        )
      }
      result <- with_replay_rng(
        cl$rng,
        switch(
          cl$transition,
          start = run(cl$design, own_frames),
          continuation = run(input, own_frames),
          phase = run(
            cl$design,
            if (length(registers) > 0L) c(list(input), registers) else input
          )
        ),
        call = call
      )
    }
    result <- replay_extract_replicate(
      result,
      cl[["replicate"]],
      cl$reps,
      call = call
    )
    result <- replay_reserve_settlement(result, cl$settlement, call = call)
    result <- replay_disposition(result, cl$disposition, call = call)
    n_recorded <- cl$n_selected
    if (!is_null(n_recorded) && nrow(result) != as.integer(n_recorded)) {
      warn_samplyr(
        c(
          "Call {k} of {n} replayed {nrow(result)} row{?s}; the receipt
         recorded {n_recorded}.",
          "i" = "The frame is probably not the frame of the execution, or the
               receipt was edited."
        ),
        class = "samplyr_warning_replay_rows"
      )
    }
  }
  result
}

#' Rebuild a rotation program's component from the occasion it records
#'
#' The program's schedule chose the active panels and numbered the visits, and
#' no receipt contains the program, so both are read from the record instead
#' of from the selection's own schedule. The pools rebuilt by the activation
#' must be the recorded ones, so a record whose panels and pools contradict
#' each other is rejected rather than replayed.
#' @param source The replayed selection.
#' @param occasion The recorded occasion, as written or as read from a file.
#' @noRd
replay_program_occasion <- function(source, occasion, call = caller_env()) {
  occ <- decode_program_occasion(occasion)
  record <- selection_assignment(source, "A replay", call = call)
  panels <- if (is_null(record)) 1L else as.integer(record$panels)
  active <- occ$active_panels
  if (
    length(active) == 0L ||
      anyDuplicated(active) > 0L ||
      !all(active %in% seq_len(panels)) ||
      length(occ$visits) != length(active)
  ) {
    abort_replay_occasion(
      occ$selection,
      "Its active panels are not panels of selection {.val {selection}}, or
       do not each have one visit.",
      call = call
    )
  }
  activation <- activate_panels(source, record, active, call = call)
  if (
    !identical(
      occasion_pool_key(activation$pools),
      occasion_pool_key(occasion$pools)
    )
  ) {
    abort_replay_occasion(
      occ$selection,
      "Activating its panels in selection {.val {selection}} does not give
       the activation pools it records.",
      call = call
    )
  }
  build_occasion_sample(
    source = source,
    record = record,
    occasion = occ$occasion,
    activation = activation,
    schedule_digest = occ$schedule_digest,
    execution_environment = capture_execution_environment(),
    extra = occ[c(
      "selection",
      "entry_period",
      "period",
      "subround",
      "n_subrounds",
      "visits"
    )],
    visit_schedule = data.frame(
      panel = active,
      occasion = occ$occasion,
      visit = occ$visits
    )
  )
}
