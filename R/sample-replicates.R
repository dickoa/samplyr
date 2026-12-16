#' Test whether a tbl_sample contains multiple replicates
#'
#' A stack as executed is replicated when execution recorded more than one
#' replicate, even when random-size draws left all but one of them empty
#' and the rows show one replicate or none. A row-modified sample is judged
#' by its rows, so one complete replicate filtered from the stack is a
#' single sample. TRUE for `c(1, NA)` by design. Guarded callers reject NA
#' first with `check_single_replicate()`.
#' @noRd
has_multiple_replicates <- function(x) {
  if (!".replicate" %in% names(x)) {
    return(FALSE)
  }
  length(unique(x$.replicate)) > 1L || recorded_replicates(x) > 1L
}

#' Replicates execution recorded for a stack whose rows are unmodified
#'
#' Zero for a sample without that record or with modified rows.
#' @noRd
recorded_replicates <- function(x) {
  if ("rows" %in% sample_modifications(x)) {
    return(0L)
  }
  length(attr(x, "metadata")$replicate_rows)
}

#' Number of replicates in a stack, empty replicates included
#' @noRd
n_replicates <- function(x) {
  max(recorded_replicates(x), length(unique(x$.replicate)))
}

#' Check that a tbl_sample has at most one replicate
#' @noRd
check_single_replicate <- function(x, fn_name, call = caller_env()) {
  if (!".replicate" %in% names(x)) {
    return(invisible(NULL))
  }
  if (anyNA(x$.replicate)) {
    abort_samplyr(
      "{.field .replicate} must contain no {.code NA} values.",
      call = call,
      class = "samplyr_error_replicated_sample_unsupported"
    )
  }
  if (has_multiple_replicates(x)) {
    n_reps <- n_replicates(x)
    filled <- unique(x$.replicate)
    first <- if (length(filled) > 0L) min(filled)
    abort_samplyr(
      c(
        "{.fn {fn_name}} requires a single replicate.",
        "i" = "This sample has {n_reps} replicates.",
        "i" = if (is_null(first)) {
          "Every replicate is empty."
        } else {
          "Select one replicate first, for example with
           {.code dplyr::filter(x, .replicate == {first})}."
        }
      ),
      class = "samplyr_error_replicated_sample_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' Test whether a row-modified sample is exactly one complete replicate
#'
#' Exempts `filter(.replicate == 1)` from the modified-rows check when the rows
#' match their `.sample_id` block and stored per-replicate hash. It requires
#' a row, because only a row identifies the replicate.
#' @noRd
is_complete_replicate <- function(x) {
  meta <- attr(x, "metadata")
  counts <- meta$replicate_rows
  if (
    is_null(counts) ||
      is_null(names(counts)) ||
      !all(c(".replicate", ".sample_id") %in% names(x))
  ) {
    return(FALSE)
  }
  r <- unique(x$.replicate)
  if (length(r) != 1L || is.na(r)) {
    return(FALSE)
  }
  pos <- match(as.character(r), names(counts))
  if (is.na(pos)) {
    return(FALSE)
  }
  ids <- x$.sample_id
  end <- sum(counts[seq_len(pos)])
  start <- end - counts[pos] + 1L
  structural_ok <- !anyNA(ids) &&
    length(ids) == counts[pos] &&
    anyDuplicated(ids) == 0L &&
    min(ids) == start &&
    max(ids) == end
  if (!structural_ok) {
    return(FALSE)
  }

  integrity <- meta$integrity
  rep_hash <- integrity$replicate_hashes[[as.character(r)]]
  if (!is_null(rep_hash)) {
    if (!all(integrity$cols %in% names(x))) {
      return(FALSE)
    }
    return(identical(protected_values_hash(x, integrity$cols), rep_hash))
  }
  TRUE
}

#' The replicate a sample was extracted as, or NULL
#'
#' A sample that records `extracted_from` was made one sample already. An
#' unmade extraction is one complete replicate of a stack whose rows were
#' changed, by `filter(.replicate == r)` or base indexing, since an
#' unfiltered stack with empty replicates also contains the rows of one
#' replicate and remains a stack.
#' @noRd
extracted_replicate_id <- function(x) {
  meta <- attr(x, "metadata")
  if (!is_null(meta$extracted_from)) {
    return(as.integer(meta$extracted_from$replicate))
  }
  if (length(meta$replicate_rows) < 2L || !is_complete_replicate(x)) {
    return(NULL)
  }
  changed <- "rows" %in%
    sample_logged_modifications(x) ||
    (!is_null(meta$integrity) &&
      identical(verify_sample_integrity(x, meta$integrity), "rows"))
  if (!changed) {
    return(NULL)
  }
  as.integer(unique(x$.replicate))
}

#' How far a replicate's `.sample_id` runs past its digest's row numbers
#'
#' A digest numbers the selected rows of each replicate from 1, while
#' `.sample_id` keeps the numbering of the stack. The offset is recorded when
#' the replicate becomes a separate sample, because finalizing it with
#' fieldwork outcomes can remove its first rows, and is read from the rows of
#' an unmade extraction. It
#' is 0 for any other sample.
#' @noRd
replicate_sample_id_offset <- function(x) {
  offset <- attr(x, "metadata")$extracted_from$sample_id_offset
  if (!is_null(offset)) {
    return(as.integer(offset))
  }
  ids <- x[[".sample_id"]]
  if (length(ids) > 0L && !is_null(extracted_replicate_id(x))) {
    return(as.integer(min(ids)) - 1L)
  }
  0L
}

#' Make one complete replicate of a stack a separate sample
#'
#' Used where a transformation rebuilds the metadata of a sample: finalizing
#' with fieldwork outcomes, weight sharing, a continuation and a new phase.
#' The counts, seeds and modification mark of the stack are removed from the
#' current state, its empty parents and
#' frame digest are cut to the replicate, and the integrity record is
#' rebuilt from the rows, so a later edit is caught as on any sample. Only
#' `extracted_from` keeps the stack, for a receipt to replay. `.replicate`
#' and `.sample_id` keep their stack values.
#'
#' A replay passes the replicate it kept as `r`, because an empty replicate,
#' which a replay on another frame can select, has no row to identify it.
#' `r` is used as given only for such an empty replicate. A replicate with
#' rows is verified from them.
#' @noRd
normalize_extracted_replicate <- function(x, r = NULL) {
  meta <- attr(x, "metadata")
  if (!is_null(meta$extracted_from)) {
    return(x)
  }
  counts <- meta$replicate_rows
  empty <- !is_null(r) &&
    nrow(x) == 0L &&
    length(counts) >= 2L &&
    identical(unname(counts[as.character(r)]), 0L)
  if (!empty) {
    r <- extracted_replicate_id(x)
  }
  if (is_null(r)) {
    return(x)
  }
  r <- as.integer(r)
  meta$extracted_from <- list(
    replicate = r,
    reps = as.integer(meta$reps %||% length(counts)),
    # Digest traces number rows within the replicate, from 1.
    sample_id_offset = if (empty) {
      as.integer(sum(counts[seq_len(r - 1L)]))
    } else {
      as.integer(min(x$.sample_id)) - 1L
    }
  )
  # The seed the replicate drew from, for the seed-reuse check.
  if (length(meta$replicate_seeds) >= r) {
    meta$extracted_from$seed <- as.integer(meta$replicate_seeds[[r]])
  }
  meta$reps <- NULL
  meta$replicate_rows <- NULL
  meta$replicate_seeds <- NULL
  meta$replicates_complete <- NULL
  meta$modified <- NULL
  own <- function(ep) {
    rep_of <- ep$replicate %||% NA
    is.na(rep_of) || identical(as.integer(rep_of), r)
  }
  meta$empty_parents <- Filter(own, meta$empty_parents %||% list())
  if (!is_null(meta$empty_pools)) {
    meta$empty_pools <- Filter(own, meta$empty_pools)
  }
  meta$frame_digest <- scope_digest_to_replicate(meta$frame_digest, r)
  meta$prev_phase <- get_prev_phase(x, r)
  meta$n_selected <- nrow(x)
  meta$integrity <- sample_integrity_record(
    x,
    get_design(x),
    get_stages_executed(x)
  )
  attr(x, "metadata") <- meta
  x
}

#' The previous phase a sample stores, never cut to a replicate
#'
#' See `get_prev_phase()` for the phase a filtered replicate was drawn from.
#' @noRd
sample_prev_phase <- function(x) {
  attr(x, "metadata")$prev_phase
}

#' The previous phase of a sample, cut to the replicate it is
#'
#' A later phase drawn from a replicated phase 1 keeps the whole stack,
#' and each of its replicates was drawn from its own replicate's rows, in
#' stack order, which its `.phase1_row` numbers. One replicate filtered from
#' it reads that replicate of phase 1, as a separate sample, as the frame
#' digest and the execution records are read.
#'
#' Only a stack is cut, with the predicate that execute() uses to keep the
#' replicates. A phase 1 that was already a separate sample, such as one
#' replicate extracted from an earlier stack before new replicates were drawn
#' from it, is not cut, because the `.replicate` of its rows refers to the
#' earlier execution, not this one.
#' @noRd
get_prev_phase <- function(x, r = extracted_replicate_id(x)) {
  meta <- attr(x, "metadata")
  prev <- sample_prev_phase(x)
  if (
    !is_null(meta$extracted_from) ||
      is_null(r) ||
      !is_tbl_sample(prev$sample) ||
      !has_multiple_replicates(prev$sample) ||
      all(prev$sample$.replicate %in% r)
  ) {
    return(prev)
  }
  rows <- which(prev$sample$.replicate %in% r)
  prev$sample <- normalize_extracted_replicate(prev$sample[rows, ], r = r)
  prev
}

#' Cut a replicated digest to one replicate
#'
#' Keeps the selected traces of replicate `r`, with their `replicate` column,
#' which `joint_expectation()` reads to place the rows, and recounts each
#' pool's `n_realized` from them. A stage without replicate traces, such as
#' a stage omitted from a replicated multi-stage digest, is kept as recorded.
#' @noRd
scope_digest_to_replicate <- function(digest, r) {
  if (is_null(digest) || length(digest$stages) == 0L) {
    return(digest)
  }
  digest$stages <- lapply(digest$stages, function(st) {
    sel <- st$selected
    if (is_null(sel) || !"replicate" %in% names(sel)) {
      return(st)
    }
    sel <- sel[sel$replicate == r, , drop = FALSE]
    st$selected <- sel
    if (!is_null(st$pools) && "n_realized" %in% names(st$pools)) {
      st$pools$n_realized <- tabulate(
        match(sel$pool_id, st$pools$pool_id),
        nrow(st$pools)
      )
    }
    st
  })
  digest
}
