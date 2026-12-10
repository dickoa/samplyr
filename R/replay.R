#' Replay an execution receipt
#'
#' Re-executes a design exactly as recorded in its execution receipt,
#' passing the stored `seed`, `stages`, `panels`, and `reps` back to
#' [execute()].
#'
#' @details
#' Given the same frame and compatible recorded implementations, the replayed
#' sample is identical to the original: the same rows in the same order, the
#' same weights and design columns, and the same `.panel` and `.replicate`
#' assignments. Only the execution timestamp differs. Replay restores the
#' execution-time RNG configuration and then the caller's RNG state. It
#' warns when recorded R or package versions differ.
#'
#' When the design was saved with a frame fingerprint, `frame` is compared
#' against it before replaying. A differing frame still yields a valid sample,
#' but not the recorded one, so the default is to error. Several frames are
#' compared one by one, and a mismatch names the register by position and
#' recorded label. A wrong number of frames is refused. After replaying, the row
#' count is checked against the receipt's `n_selected`.
#'
#' A `chained` sample, produced by several [execute()] calls, is replayed call
#' by call, each under its own seed, stages and RNG kind. The first call and
#' each continuation read the frames given here, a new phase reads the phase
#' replayed before it, and an occasion reads its replayed master. An occasion of
#' a [rotation_program()] is rebuilt from the panels, visits and activation
#' pools its receipt records, not from the selection's own schedule. A record
#' whose panels and pools contradict each other, or an occasion recorded under a
#' schedule other than its master's, is refused. Inherited panels and replicates
#' are carried rather than declared again. A call recorded with `replicate`
#' keeps that replicate of its replayed stack before its settlement or the next
#' call, and a replicate the call did not draw is refused. The fingerprints
#' cover every call's frames, and the row count is checked after each call. A
#' call run without a seed is refused, unless it never read R's random stream,
#' as a draw from permanent random numbers does not, which [execute()]
#' records. When a new phase was drawn from a
#' sample modified after its execution, the record starts at that phase, and its
#' frame must be the modified sample as the `tbl_sample` it was.
#'
#' A chained receipt that does not record its earlier calls (a continuation
#' of a modified sample, or a file written before receipts recorded earlier
#' calls) is refused. The refusal
#' carries the final call's `seed` and `stages` as fields and gives the
#' recipe. Rebuild the sample that call ran on by replaying its own receipt,
#' or keep it when it was modified, since no receipt rebuilds a modified
#' sample. Then run
#' `execute(earlier, frame, seed = seed, stages = stages)` for a continuation,
#' or `execute(design, earlier, seed = seed)` for a new phase. That
#' reproduces the sample exactly under the same RNG kind, which the refusal
#' names since a direct [execute()] does not set it.
#'
#' A shared-weight sample re-executes the source selection against `frame`,
#' then re-applies the recorded transformation to `links` and `targets`.
#' Those are not in the file, so replay checks the source and the result
#' against the hashes the file records. A source that does not reproduce
#' means `frame` is wrong, and a result that does not means `links` or
#' `targets` is.
#'
#' A frame collection replays each component against its register, with
#' `frame` a list named by component. Every component is checked before any
#' runs. The results are stacked through [stack_frames()] rather than by
#' restoring attributes, so a register that has lost the membership column,
#' or whose key is no longer unique, is reported as that. Shared-weight
#' samples and collections are accepted both from a file and live.
#'
#' For a registered custom method, the receipt records a fingerprint of the
#' implementation (the formals and body of the registered `sample_fn` and
#' `joint_fn`). Replay refuses when the currently registered function
#' differs, since identical registry metadata does not imply the same
#' selections. The fingerprint normalizes formatting and comments and does
#' not cover the enclosing environment, so a registered function that reads
#' from its environment can change behavior without changing its
#' fingerprint.
#'
#' A panel assignment record naming an algorithm or schema version this
#' samplyr does not know is refused. One
#' that lacks what its stated version requires, or is not a set of named
#' fields, is refused. Neither is replayed
#' under the current law or repaired, since the assignment stage decides the
#' assignment units and filling in a missing one would replay a different
#' assignment.
#'
#' `vignette("serialization")` works through these cases with examples.
#'
#' @param x A `sampling_design` carrying an execution receipt, as
#'   returned by [read_design()] for a file written from a
#'   `tbl_sample`. A `tbl_sample` is also accepted and is replayed from
#'   its own metadata, which is useful for verifying reproducibility
#'   without a file round trip.
#' @param frame The sampling frame the receipt refers to: a data frame
#'   for a one-frame call, or the ordered list of stage frames for a
#'   call that supplied one register per stage. For a sample built by
#'   several calls, one element per call that read frames, in the form
#'   `frame` takes in [write_design()].
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param fingerprint How to respond when `frame` differs from the
#'   fingerprint stored in the design file: `"error"` (default), `"warn"`,
#'   `"inform"`, or `"ignore"`.
#' @param links,targets The link table and the target register, for a
#'   shared-weight sample only. Both are required there and refused
#'   elsewhere, so a sample is never returned untransformed to a caller
#'   expecting a transformation. The result is checked against the integrity
#'   the file records.
#'
#' @return The replayed `tbl_sample`, or the rebuilt `frame_stack` for a
#'   frame collection. When the receipt carries a frame digest, the replay
#'   captures its own digest in the same mode (`"summary"` or `"full"`) and
#'   compares pool sizes, targets, expected sizes and chances, plus chance
#'   quantiles or every unit's chance, within rounding. The units selected,
#'   and under `"full"` the units taken with certainty, must be the same
#'   exactly, since a chance can cross to one within any rounding
#'   tolerance. A difference warns with
#'   `samplyr_warning_replay_digest`. The digest describes the last call, so
#'   it catches a change in that call's frame saved without its fingerprint,
#'   and a version of samplyr or its dependencies that resolves the design
#'   differently. A change in the frame of an earlier call of a chain, such
#'   as the first phase of a two-phase sample, is caught only by the
#'   fingerprints written with `frame =`. The comparison is skipped under
#'   `fingerprint = "ignore"` and once a frame difference has been reported.
#'
#' @examples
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
#' # One register per stage replays from the same ordered list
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
#' # A second phase replays both calls from the first phase's frame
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
#' @seealso [write_design()] and [read_design()] for the receipt
#'   round trip, [validate_frame()] for checking a frame against a
#'   design before executing.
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
    recorded_digest <- get_frame_digest(x)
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
        "{.arg x} carries no execution receipt.",
        "i" = "Receipts are written by {.fn write_design} when given an
               executed {.cls tbl_sample}, and restored by
               {.fn read_design}."
      ),
      class = "samplyr_error_no_receipt"
    )
  }

  seed <- receipt$seed
  # A call that never read the random stream needs no seed.
  if (is_null(seed) && !identical(receipt$random_stream, FALSE)) {
    abort_samplyr(
      c(
        "The execution receipt has no seed, so the sample cannot be
         reproduced.",
        "i" = "Re-run {.fn execute} with {.arg seed} before saving."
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
        "This sample was produced by more than one {.fn execute} call
         (stage continuation or multi-phase).",
        "i" = "The receipt records only the final call and cannot
               reproduce the sample by itself.",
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
        setNames(diffs, rep("*", length(diffs))),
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
      check_replay_digest(recorded_digest, get_frame_digest(result))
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
        "i" = "The frame likely differs from the one used originally, or
               the receipt was edited."
      ),
      class = "samplyr_warning_replay_rows"
    )
  }
  if (check_digest) {
    check_replay_digest(recorded_digest, get_frame_digest(result))
  }

  result
}

#' Compare a replayed sample's frame digest with the recorded one
#'
#' The row count alone passed a replay that drew the same units with other
#' probabilities, after the way `frac` resolves for a custom random-size method
#' changed. The digest records each pool's size, target, expectation,
#' realization and chance, and either every unit's chance or chance quantiles
#' per pool, so comparing them catches a change in what was drawn or how,
#' whatever caused it. The replay captures in the recorded mode so that the unit
#' chances of a full digest are compared too. For a design saved without its
#' frame it is also the only check that the frame is the recorded one. Nothing
#' is compared when either side has no complete digest, as with `frame_digest =
#' "none"`, under `fingerprint = "ignore"`, or once a frame difference has been
#' reported.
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
      diffs <- c(diffs, cli::format_inline("stage {k}: unit chances"))
    }
    # A chance can cross to one within any tolerance, so these are exact.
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
    # A summary digest keeps chance quantiles per pool instead of units.
    qa <- a$chance_distribution
    qb <- b$chance_distribution
    if (
      !is_null(qa) &&
        !is_null(qb) &&
        (NROW(qa) != NROW(qb) ||
          !same(qa$chance, qb$chance) ||
          !same(qa$n_units, qb$n_units))
    ) {
      diffs <- c(diffs, cli::format_inline("stage {k}: chance distribution"))
    }
  }
  if (length(diffs) > 0) {
    warn_samplyr(
      c(
        "The replay does not match the digest recorded at execution:",
        setNames(diffs, rep("*", length(diffs))),
        "i" = "The replay drew with other pool sizes or probabilities. Either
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

#' A receipt from separately supplied registers cannot be replayed against one
#' frame: the stages would all draw from it and select different units. The
#' count is checked before any fingerprint so the caller learns the shape is
#' wrong rather than that three frames' worth of content disagrees.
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
      "x" = "Frames map to stages by position, so replay needs the same
             frames in the same order.",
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
        setNames(differences, rep("*", length(differences))),
        "i" = "Replay will be attempted, but an identical realization is
               not guaranteed."
      ),
      call = call,
      class = "samplyr_warning_replay_environment"
    )
  }
  invisible(recorded)
}

#' Refuse link arguments where they describe nothing
#'
#' Accepting and ignoring them would let a user replay an ordinary sample
#' while believing a transformation was re-applied, and get an untransformed
#' result that looks like the one they asked for.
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
             {.fn share_weights} transformation, and this object carries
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
#' It goes back through `share_weights()` rather than replaying the stored
#' operator. The operator addresses rows by position, so replaying it would
#' assume the supplied tables match a layout nothing has checked. Re-running
#' the verb holds the inputs to every rule the first call was held to.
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
        "i" = "The file records the selection and the transformation's
               arguments. The link table and the target register are supplied
               here, the way {.arg frame} is, so that neither is written into
               it.",
        "i" = "Supply the same tables the transformation was built from. The
               result is checked against the integrity the file records."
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
    c("Replaying this shared-weight sample did not reproduce it.", bullets),
    class = "samplyr_error_replay_weight_share_mismatch",
    call = call
  )
}

#' Replay every component of a collection and stack the results
#'
#' Takes both kinds: a collection read back from a file, and a live one, for
#' the same reason `replay_design()` takes both a restored design and an
#' executed sample.
#'
#' The collection is rebuilt through `stack_frames()` rather than by restoring
#' the attributes directly, so a replay is held to every structural rule a
#' first call was: a register that no longer carries the membership column, or
#' whose key has stopped being unique, is reported as that rather than
#' returned as a collection nothing else will accept.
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
#' Each call is re-run with its own seed, stages and RNG kind, on what it
#' originally read: the caller's frames for the first call, for each
#' continuation and for each occasion's draw of later stages, the replayed
#' earlier phase for a new phase, the replayed master for an occasion. Arguments a call inherited rather than declared are not
#' passed again, because execute() refuses them: panels on a sample that
#' already carries an assignment, and replicates on a replicated input.
#' @noRd
replay_execution_chain <- function(
  calls,
  frames,
  frame_digest = "summary",
  fingerprint = "error",
  call = caller_env()
) {
  # Every call's record is read before any is replayed, an occasion's too,
  # though an occasion reads the record of the master it replays.
  for (cl in calls) {
    prepare_receipt_record(cl$panel_assignment, "A replay", call = call)
  }
  counts <- chain_frame_counts(calls)
  offsets <- cumsum(c(0L, counts))
  slot <- 0L
  result <- NULL
  n <- length(calls)
  for (k in seq_len(n)) {
    cl <- calls[[k]]
    own_frames <- NULL
    if (k == 1L || cl$transition %in% c("continuation", "occasion_draw")) {
      slot <- slot + 1L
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
      # a program's, since a program takes only complete selections.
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
      if (identical(cl$transition, "phase") && !is_tbl_sample(input)) {
        abort_samplyr(
          c(
            "The first recorded call drew a new phase from an earlier
             sample, which was modified or reordered before that phase was
             drawn.",
            "i" = "Supply that earlier sample, as the {.cls tbl_sample} the
                   phase was drawn from, as its frame."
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
          phase = run(cl$design, input)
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
          "i" = "The frame likely differs from the one used originally, or
                 the receipt was edited."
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
#' no receipt holds the program, so both are read from the record instead of
#' from the selection's own schedule. The pools the activation rebuilds must be
#' the recorded ones, so a record whose panels and pools contradict each other
#' is refused rather than replayed.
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
