#' @noRd
execute_replicated <- function(
  .data,
  schedule,
  seed,
  reps,
  executor = "design",
  execution_environment,
  frame_digest = "none",
  call = caller_env()
) {
  rlang::local_error_call(call)
  # Replicates continued from one replicate of a stack continue a sample of
  # its own, which its parent record must name for a receipt to replay.
  if (identical(executor, "continuation")) {
    .data <- normalize_extracted_replicate(.data)
  }
  local_replicate_memo()
  rep_digests <- vector("list", reps)
  collect_digest <- executor == "design" &&
    !identical(frame_digest, "none")
  inherited_empty <- if (is_tbl_sample(.data)) {
    attr(.data, "metadata")$empty_parents
  } else {
    list()
  }
  inherited_pools <- if (is_tbl_sample(.data)) {
    attr(.data, "metadata")$empty_pools
  } else {
    list()
  }
  rep_seeds <- replicate_seed_values(seed, reps)
  # Stages whose structure differs between replicates are merged away.
  prefix <- list(depth = Inf, seen = list())

  ran <- run_replicates(
    seq_len(reps),
    rep_seeds,
    function(rep_seed) {
      function() {
        rlang::local_error_call(caller_env())
        if (executor == "design") {
          execute_design(
            .data,
            schedule,
            rep_seed,
            panels = NULL,
            execution_environment = execution_environment,
            frame_digest = if (collect_digest) frame_digest else "none",
            digest_depth = prefix$depth,
            replicate_part = TRUE
          )
        } else {
          execute_continuation(
            .data,
            schedule,
            rep_seed,
            panels = NULL,
            execution_environment = execution_environment,
            replicate_part = TRUE
          )
        }
      }
    },
    inherited_empty,
    inherited_pools,
    on_result = function(result, i) {
      if (collect_digest) {
        digest <- attr(result, "metadata")$frame_digest
        # A list slot per replicate, since an empty result has no digest.
        rep_digests[i] <<- list(digest)
        prefix <<- update_digest_prefix(prefix, digest)
      }
    },
    call = call
  )
  results <- ran$results
  result <- ran$last

  digest <- NULL
  if (collect_digest) {
    digest <- tryCatch(
      merge_replicated_digests(rep_digests),
      error = function(e) {
        warn_samplyr(
          c(
            "The frame digest could not be recorded for this replicated
           execution.",
            "i" = cli_literal(conditionMessage(e))
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }

  combined <- ran$combined

  # Derive metadata from inputs, not the last loop iteration.
  the_design <- if (is_sampling_design(.data)) .data else get_design(.data)
  the_stages <- if (executor == "design") {
    schedule$stages
  } else {
    c(get_stages_executed(.data), schedule$stages)
  }

  integrity <- replicated_integrity(
    combined,
    the_design,
    the_stages,
    seq_len(reps),
    results
  )

  stack <- new_tbl_sample(
    data = combined,
    design = the_design,
    stages_executed = the_stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      reps = reps,
      replicate_seeds = rep_seeds,
      replicate_rows = replicate_row_counts(results, seq_len(reps)),
      continued_from = if (identical(executor, "continuation")) {
        continuation_parent_record(.data)
      },
      prev_phase = sample_prev_phase(result),
      execution_environment = execution_environment,
      integrity = integrity,
      frame_digest = digest,
      frame_schedule = schedule_record(schedule),
      empty_parents = ran$empty_parents,
      empty_pools = ran$empty_pools,
      stream_stages = ran$stream_stages,
      # A replicated run draws no PRN stage, so the record is the parent's.
      prn_record = sample_prn_record(.data),
      unit_columns = attr(result, "metadata")$unit_columns,
      # Each replicate ran every stage and phase itself, or shares only a
      # phase 1 that could select nothing else.
      replicates_complete = identical(executor, "design") &&
        shares_no_random_phase(sample_prev_phase(result))
    )
  )
  if (identical(executor, "continuation")) {
    stack <- carry_replicated_records(stack, .data)
  }
  stack
}

#' Replicate ids of a stacked sample that have zero rows
#'
#' Empty replicates have no rows in the stacked data, so they are
#' invisible to the .replicate column. They are recovered from the
#' per-replicate row counts recorded at execution
#' (metadata$replicate_rows), with metadata$reps as a fallback for
#' samples without replicate_rows.
#' @noRd
find_empty_replicates <- function(sample) {
  meta <- attr(sample, "metadata")
  counts <- meta$replicate_rows
  if (!is_null(counts) && !is_null(names(counts))) {
    return(names(counts)[counts == 0L])
  }
  reps <- meta$reps
  if (is_null(reps) || !".replicate" %in% names(sample)) {
    return(character(0))
  }
  present <- unique(sample$.replicate)
  if (length(present) < reps) {
    return(as.character(setdiff(seq_len(reps), present)))
  }
  character(0)
}

#' Stop with an error for a sample with rows without a replicate id
#'
#' The replicate loop would assign a row without a replicate to every
#' replicate.
#' @noRd
check_replicate_ids <- function(x, role, call = caller_env()) {
  if (!".replicate" %in% names(x) || !anyNA(x$.replicate)) {
    return(invisible(NULL))
  }
  n_missing <- sum(is.na(x$.replicate))
  abort_samplyr(
    c(
      "The {role} sample has {n_missing} row{?s} with a missing
       {.field .replicate}.",
      "i" = "Each row of a replicated sample must have the number of its
             replicate in {.field .replicate}."
    ),
    class = "samplyr_error_replicated_sample_unsupported",
    call = call
  )
}

#' Check that a tbl_sample entering execution has no empty replicates
#'
#' A verified single-replicate extraction (filter(.replicate == r) of a
#' complete nonempty replicate) is a standalone sample. Empty siblings
#' recorded in the parent metadata are irrelevant to it.
#' @noRd
check_no_empty_replicates <- function(x, blocked, call = caller_env()) {
  if (identical(sample_modifications(x), "rows") && is_complete_replicate(x)) {
    return(invisible(NULL))
  }
  empty_reps <- find_empty_replicates(x)
  if (length(empty_reps) > 0) {
    abort_empty_replicate(x, empty_reps, blocked = blocked, call = call)
  }
  invisible(NULL)
}

#' Abort when empty replicates block further execution
#'
#' A replicate with zero rows (an accepted empty realization under
#' on_empty = "warn"/"silent") cannot serve as the frame for a later
#' phase or as the basis for continuing later stages. Without this
#' check the replicate loop, which reads replicate ids from the data,
#' would silently skip empty replicates and condition all downstream
#' results on nonempty realizations. The error names the replicates,
#' phase, and random-size method(s) so the failure is traceable to the
#' design, and warns against dropping empty replicates for the same
#' conditioning reason.
#' @noRd
abort_empty_replicate <- function(
  sample,
  r,
  blocked = c("phase", "stages"),
  call = caller_env()
) {
  blocked <- with_error_class(
    rlang::arg_match(blocked),
    "samplyr_error_internal"
  )
  design <- get_design(sample)
  stages_exec <- get_stages_executed(sample)
  rs_methods <- unique(unlist(lapply(stages_exec, function(i) {
    spec <- design$stages[[i]]$draw_spec
    if (is_random_size_method(spec)) {
      spec$method
    } else {
      NULL
    }
  })))
  phase <- sample_phase_number(sample)
  title <- design$title

  if (blocked == "phase") {
    header <- "Replicate{cli::qty(r)}{?s} {r} of the phase-{phase} sample {cli::qty(r)}{?is/are} empty, so phase {phase + 1L} cannot be executed."
    blocked_txt <- paste0("phase-", phase + 1L, " execution")
  } else {
    header <- "Replicate{cli::qty(r)}{?s} {r} {cli::qty(r)}{?is/are} empty, so the remaining stages cannot be executed."
    blocked_txt <- "continuing the remaining stages"
  }

  method_bullet <- if (length(rs_methods) > 0) {
    c(
      "i" = "Empty realizations are possible under random-size method{?s} {.val {rs_methods}}."
    )
  } else {
    c(
      "i" = "Empty realizations are possible under Bernoulli and Poisson sampling."
    )
  }

  abort_samplyr(
    c(
      header,
      if (!is_null(title)) c("i" = "Design: {.val {title}}."),
      method_bullet,
      "i" = "Increase the expected sample size, use a fixed-size method, or
             remove the empty replicates and account for them before
             {blocked_txt}.",
      "i" = "Results computed without the empty replicates are conditional on
             nonempty realizations, which can bias simulation summaries."
    ),
    class = "samplyr_error_empty_phase_replicate",
    call = call
  )
}

#' Stack the per-replicate results of one execution
#'
#' One `vctrs::vec_rbind()` pass, linear in the number of replicates. It
#' follows `rbind()`
#' on data frames: blocks with no rows are ignored, since a replicate that
#' ended at an earlier stage lacks the later stages' columns, and when
#' every block is empty the first one is returned. Nonempty blocks come
#' from one frame and design, so a column mismatch among them is rejected
#' rather than filled with `NA`.
#' @noRd
stack_replicates <- function(results) {
  if (length(results) == 0L) {
    return(NULL)
  }
  filled <- results[vapply(results, nrow, integer(1)) > 0L]
  if (length(filled) == 0L) {
    return(results[[1]])
  }
  cols <- names(filled[[1]])
  same <- vapply(
    filled,
    function(df) length(df) == length(cols) && all(names(df) %in% cols),
    logical(1)
  )
  if (!all(same)) {
    abort_internal(
      "Internal error: replicate results have different columns."
    )
  }
  stacked <- vctrs::vec_rbind(!!!filled)
  # vctrs drops the dimension names of matrix columns. The blocks come from
  # one frame, so give back the names they share.
  for (col in cols) {
    first <- dimnames(filled[[1]][[col]])
    if (!is.array(stacked[[col]]) || is_null(first)) {
      next
    }
    blocks <- lapply(filled, function(df) dimnames(df[[col]]))
    if (!all(vapply(blocks, function(d) identical(d[-1L], first[-1L]), TRUE))) {
      next
    }
    rows <- lapply(blocks, function(d) d[[1L]])
    if (any(vapply(rows, is_null, TRUE))) {
      rows <- list(NULL)
    }
    values <- stacked[[col]]
    dimnames(values) <- c(list(unlist(rows)), first[-1L])
    stacked[[col]] <- values
  }
  stacked
}

#' Row locations of each replicate in its stack, in replicate order
#' @noRd
replicate_blocks <- function(results) {
  sizes <- vapply(results, nrow, integer(1))
  starts <- cumsum(sizes) - sizes + 1L
  lapply(seq_along(sizes), function(k) {
    seq.int(starts[[k]], length.out = sizes[[k]])
  })
}

#' Seeds for the replicates of one execution
#'
#' Consecutive seeds do not give independent first draws in R: a start drawn
#' from one uniform, as at a systematic stage, coincides across seeds
#' `s, s + 1, ...` less often than for independent draws, which makes the
#' replicates negatively correlated. The seeds are therefore drawn from
#' `seed` and recorded, so each replicate can still be rerun alone.
#' @return An integer vector of `reps` distinct seeds, or NULL without a seed.
#' @noRd
replicate_seed_values <- function(seed, reps) {
  if (is_null(seed)) {
    return(NULL)
  }
  withr::with_seed(seed, sample.int(.Machine$integer.max, reps))
}

#' Stop with an error for a linked draw restarted from the seed of an earlier
#' call
#'
#' A continuation or a new phase run with the seed recorded by an earlier
#' call of its input starts the random stream at the same point as that
#' draw, so the two selections are not independent and the weights do not
#' match the inclusion probabilities. Only stages whose selection used the
#' stream count, in both calls. Replicated runs are compared too, since the
#' replicate seeds of both calls are drawn from the same `seed`.
#' @noRd
abort_reused_stage_seed <- function(result, seed, linked, stages, call) {
  if (
    is_null(seed) ||
      !any(stages_read_stream(
        attr(result, "metadata"),
        get_design(result),
        stages
      ))
  ) {
    return(invisible(NULL))
  }
  reps <- attr(result, "metadata")$reps
  reused <- vapply(
    Filter(is_tbl_sample, linked),
    function(s) chain_read_seed(s, as.integer(seed), reps),
    logical(1)
  )
  if (!any(reused)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      if (is_null(reps)) {
        "Seed {.val {seed}} was used by an earlier call of this sample."
      } else {
        "A replicate seed drawn from seed {.val {seed}} was used by an earlier
         call of this sample."
      },
      "x" = "The random stream restarts, so the two selections are not
             independent, whereas the weights assume independent randomization
             in each call.",
      "i" = "Use a different seed for each call. The check detects only a
             reused seed, and distinct seeds do not by themselves make two
             selections independent."
    ),
    class = "samplyr_error_stage_seed_reused",
    call = call
  )
}

#' Whether a call of a sample's chain read the random stream from `seed`
#'
#' Walks the sample's own call, the calls it continued and its earlier
#' phases. A replicated call with `reps` uses the replicate seeds drawn from
#' `seed`. For a replicate extracted from a stack, each replicated call of
#' the chain is compared through the seed of that replicate. The replicate
#' index changes at each earlier phase that was itself an extracted
#' replicate.
#' @noRd
chain_read_seed <- function(sample, seed, reps = NULL) {
  view <- chain_view_of_sample(normalize_extracted_replicate(sample))
  followed <- view$meta$extracted_from$replicate
  new_seeds <- if (is_null(reps)) seed else replicate_seed_values(seed, reps)
  repeat {
    step <- chain_predecessor(view)
    continued <- identical(step$transition, "continuation")
    own <- setdiff(
      view$stages_executed,
      if (continued) step$view$stages_executed
    )
    if (
      call_restarted_by(view, seed, new_seeds, followed, !is_null(reps)) &&
        any(stages_read_stream(view$meta, view$design, own))
    ) {
      return(TRUE)
    }
    if (is_null(step$view)) {
      return(FALSE)
    }
    view <- step$view
    followed <- view$meta$extracted_from$replicate %||% followed
  }
}

#' Whether a new call restarts the stream of a call of the chain
#'
#' `new_seeds` are the seeds the new call draws from: `seed`, or its replicate
#' seeds. The earlier call drew the replicate `followed` from the seed at that
#' position of its replicate seeds, an extracted replicate from its own seed,
#' and a single sample from its seed. A whole stack is restarted when one of
#' its replicate seeds is among `new_seeds`. Without recorded replicate seeds,
#' it is restarted by a replicated call with the same `seed`.
#' @noRd
call_restarted_by <- function(view, seed, new_seeds, followed, replicated) {
  meta <- view$meta
  if (!is_null(followed) && length(meta$replicate_seeds) >= followed) {
    return(as.integer(meta$replicate_seeds[[followed]]) %in% new_seeds)
  }
  extracted <- meta$extracted_from
  if (!is_null(extracted$seed)) {
    return(extracted$seed %in% new_seeds)
  }
  if (length(meta$replicate_seeds) > 0L) {
    return(any(as.integer(meta$replicate_seeds) %in% new_seeds))
  }
  if (!is_null(meta$reps %||% extracted$reps)) {
    return(replicated && identical(view$seed, seed))
  }
  !is_null(view$seed) && as.integer(view$seed) %in% new_seeds
}

#' Whether each stage drew from the random stream
#'
#' Read from `stream_stages`, the stages whose selection changed the state of
#' the session's generator at execution. Without that record, every stage not
#' on permanent random numbers is counted.
#' @noRd
stages_read_stream <- function(meta, design, stages) {
  recorded <- meta$stream_stages
  vapply(
    stages,
    function(k) {
      if (is_null(recorded)) {
        is_null(design$stages[[k]]$draw_spec$prn)
      } else {
        k %in% recorded
      }
    },
    logical(1)
  )
}

#' Do replicates that share an earlier phase still vary with every selection?
#'
#' Only a phase shown to admit no other selection qualifies. For any other
#' shared phase, its variance is absent from random groups.
#' @noRd
shares_no_random_phase <- function(prev_phase) {
  is_null(prev_phase) ||
    (is_tbl_sample(prev_phase$sample) &&
      phase1_is_fixed_one_unit(prev_phase$sample))
}

#' Were the source's replicates independent at every stage and phase?
#'
#' A continuation or a later phase extends each source replicate, so its
#' result is complete when the source was. An empty source replicate cannot
#' be dropped in between, because `check_no_empty_replicates()` rejects it
#' first.
#' @noRd
replicates_carried <- function(source) {
  isTRUE(attr(source, "metadata")$replicates_complete)
}

#' @noRd
execute_replicated_continuation <- function(
  sample,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "none",
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (!is_null(panels)) {
    abort_samplyr(
      "{.arg panels} cannot be used with a replicated sample.",
      call = call,
      class = "samplyr_error_replicated_sample_unsupported"
    )
  }

  rep_ids <- sort(unique(sample$.replicate))
  rep_seeds <- replicate_seed_values(seed, length(rep_ids))
  rep_rows <- replicate_row_locations(sample$.replicate, rep_ids)
  meta <- attr(sample, "metadata")
  if (!is_null(meta$unit_columns)) {
    # Checked once on the stack, so every replicate has the same columns.
    carry <- sample_unit_columns(
      sample,
      get_design(sample),
      max(get_stages_executed(sample)),
      by = ".replicate"
    )
    meta$unit_columns$vars <- carry$vars
    meta$unit_columns$judged <- union(carry$judged, names(sample))
  }
  i <- 0L
  ran <- run_replicates(
    rep_ids,
    rep_seeds,
    function(rep_seed) {
      i <<- i + 1L
      rep_sample <- sample[rep_rows[[i]], ]
      rep_sample$.replicate <- NULL
      rep_meta <- meta
      rep_meta$prev_phase <- get_prev_phase(sample, rep_ids[i])
      # Restore the sample class after subsetting.
      rep_sample <- new_tbl_sample(
        data = rep_sample,
        design = get_design(sample),
        stages_executed = get_stages_executed(sample),
        seed = attr(sample, "seed"),
        metadata = rep_meta
      )
      function() {
        rlang::local_error_call(caller_env())
        execute_continuation(
          rep_sample,
          schedule,
          rep_seed,
          panels = NULL,
          execution_environment = execution_environment,
          replicate_part = TRUE
        )
      }
    },
    attr(sample, "metadata")$empty_parents,
    attr(sample, "metadata")$empty_pools,
    call = call
  )
  results <- ran$results
  combined <- ran$combined

  # Derive metadata from inputs.
  the_design <- get_design(sample)
  already_executed <- get_stages_executed(sample)
  cont_stages <- schedule$stages

  # Continued stages are replicate-specific.
  digest <- NULL
  if (!identical(frame_digest, "none")) {
    prior <- read_frame_digest(sample)
    if (!is_null(prior) && !identical(prior$status, "invalidated")) {
      digest <- prior
      digest$status <- "partial"
    }
  }

  stack <- new_tbl_sample(
    data = combined,
    design = the_design,
    stages_executed = c(already_executed, cont_stages),
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      frame_digest = digest,
      reps = length(rep_ids),
      replicate_seeds = rep_seeds,
      replicate_rows = replicate_row_counts(results, rep_ids),
      continued_from = continuation_parent_record(sample),
      prev_phase = sample_prev_phase(sample),
      replicates_complete = replicates_carried(sample),
      execution_environment = execution_environment,
      frame_schedule = schedule_record(schedule),
      empty_parents = ran$empty_parents,
      empty_pools = ran$empty_pools,
      stream_stages = ran$stream_stages,
      prn_record = sample_prn_record(sample),
      unit_columns = attr(ran$last, "metadata")$unit_columns,
      integrity = replicated_integrity(
        combined,
        the_design,
        c(already_executed, cont_stages),
        rep_ids,
        results
      )
    )
  )
  carry_replicated_records(stack, sample)
}

#' One replicate's slice of a replicated previous-phase sample
#'
#' Restores the `tbl_sample` class so `prepare_multiphase_frame()` recognizes
#' it as a phase rather than an ordinary frame.
#' @noRd
replicate_phase_source <- function(source_sample, rows) {
  sub <- source_sample[rows, ]
  sub$.replicate <- NULL
  new_tbl_sample(
    data = sub,
    design = get_design(source_sample),
    stages_executed = get_stages_executed(source_sample),
    seed = attr(source_sample, "seed"),
    metadata = attr(source_sample, "metadata")
  )
}

#' Execute a design on replicated multi-phase frame(s)
#'
#' When one or more replicated tbl_samples are passed as frames to a new
#' sampling_design, each replicate must be sampled independently. Non-replicated
#' frames are left unchanged across replicates.
#' @noRd
execute_replicated_multiphase <- function(
  design,
  schedule,
  seed,
  execution_environment,
  call = caller_env()
) {
  # Repeated schedule entries alias one previous phase.
  supplied <- vector("list", schedule$n_supplied)
  for (entry in schedule$entries) {
    supplied[[entry$frame_index]] <- entry$frame
  }
  source_sample <- supplied[[1]]

  rep_ids <- sort(unique(source_sample$.replicate))

  # Validate all replicate phase keys before drawing.
  rep_rows <- replicate_row_locations(source_sample$.replicate, rep_ids)
  replicate_frames <- lapply(rep_rows, function(rows) {
    replicate_phase_source(source_sample, rows)
  })
  prev_design <- get_design(source_sample)
  phase_link_vars <- phase_link_vars_of(list(
    design = prev_design,
    stages = get_stages_executed(source_sample),
    sample = source_sample
  ))
  for (i in seq_along(rep_ids)) {
    rep_supplied <- supplied
    rep_supplied[[1]] <- replicate_frames[[i]]
    check_phase_key_invariance(
      schedule_swap_frames(schedule, rep_supplied),
      design,
      phase_link_vars,
      list(
        design = prev_design,
        stages = get_stages_executed(source_sample),
        sample = replicate_frames[[i]]
      ),
      call = call
    )
  }

  rep_seeds <- replicate_seed_values(seed, length(rep_ids))
  i <- 0L
  ran <- run_replicates(
    rep_ids,
    rep_seeds,
    function(rep_seed) {
      i <<- i + 1L
      # Remap this validated subset to each scheduled stage.
      rep_frames <- supplied
      rep_frames[[1]] <- replicate_frames[[i]]
      function() {
        execute_design(
          design,
          schedule_swap_frames(schedule, rep_frames),
          rep_seed,
          panels = NULL,
          execution_environment = execution_environment,
          frame_digest = "none",
          replicate_part = TRUE,
          call = call
        )
      }
    },
    list(),
    list(),
    call = call
  )
  results <- ran$results
  combined <- ran$combined

  the_stages <- schedule$stages

  new_tbl_sample(
    data = combined,
    design = design,
    stages_executed = the_stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      reps = length(rep_ids),
      replicate_seeds = rep_seeds,
      replicate_rows = replicate_row_counts(results, rep_ids),
      # Retain the complete replicated parent phase.
      prev_phase = list(
        design = get_design(source_sample),
        stages = get_stages_executed(source_sample),
        sample = source_sample
      ),
      replicates_complete = replicates_carried(source_sample),
      execution_environment = execution_environment,
      frame_schedule = schedule_record(schedule),
      empty_parents = ran$empty_parents,
      empty_pools = ran$empty_pools,
      stream_stages = ran$stream_stages,
      integrity = replicated_integrity(
        combined,
        design,
        the_stages,
        rep_ids,
        results
      )
    )
  )
}

#' Run one execution per replicate and stack the results
#'
#' `make_run(seed)` returns the execution of one replicate as a function of
#' no arguments, run under that replicate's seed. Each replicate's events
#' are tagged with its id, and `on_result(result, i)` sees each result
#' before the next replicate runs. Of the empty-parent record, each
#' replicate keeps only what it added to `inherited_empty`.
#' @noRd
run_replicates <- function(
  ids,
  seeds,
  make_run,
  inherited_empty,
  inherited_pools,
  on_result = NULL,
  call
) {
  rlang::local_error_call(call)
  results <- vector("list", length(ids))
  empty_parents <- inherited_empty
  empty_pools <- inherited_pools
  streams <- vector("list", length(ids))
  result <- NULL
  for (i in seq_along(ids)) {
    r <- ids[i]
    rep_seed <- seeds[i]
    run_one <- make_run(rep_seed)
    result <- tag_replicate_events(
      if (!is_null(rep_seed)) {
        withr::with_seed(rep_seed, run_one())
      } else {
        run_one()
      },
      replicate = r
    )
    if (!is_null(on_result)) {
      on_result(result, i)
    }
    streams[i] <- list(attr(result, "metadata")$stream_stages)
    added <- attr(result, "metadata")$empty_parents
    added <- added[setdiff(seq_along(added), seq_along(inherited_empty))]
    empty_parents <- c(empty_parents, tag_empty_parents(added, r))
    empty_pools <- carry_empty_pools(
      empty_pools,
      attr(result, "metadata")$empty_pools,
      inherited_pools,
      r
    )
    df <- as.data.frame(result)
    df$.replicate <- rep.int(r, nrow(df))
    results[[i]] <- df
  }
  combined <- stack_replicates(results)
  combined$.sample_id <- seq_len(nrow(combined))
  list(
    results = results,
    combined = combined,
    last = result,
    empty_parents = empty_parents,
    empty_pools = empty_pools,
    stream_stages = if (!any(vapply(streams, is_null, logical(1)))) {
      sort(unique(unlist(streams)))
    }
  )
}

#' The number of rows of each replicate, named by replicate id
#' @noRd
replicate_row_counts <- function(results, ids) {
  setNames(vapply(results, nrow, integer(1)), as.character(ids))
}

#' Integrity record of a stacked replicated sample, with one hash per replicate
#' @noRd
replicated_integrity <- function(combined, design, stages, ids, results) {
  integrity <- sample_integrity_record(combined, design, stages)
  integrity$replicate_hashes <- replicate_integrity_hashes(
    combined,
    integrity$cols,
    ids,
    rows = replicate_blocks(results)
  )
  integrity
}
