#' Detect a tbl_sample whose class was stripped
#'
#' Accepting one as a frame would rerun stage 1 on inherited weights. The
#' column fallback needs the full signature, not a lone `.weight` column.
#' @noRd
looks_like_stripped_tbl_sample <- function(x) {
  if (is_tbl_sample(x) || !is.data.frame(x)) {
    return(FALSE)
  }

  has_provenance <-
    is_sampling_design(attr(x, "design")) &&
    !is_null(attr(x, "stages_executed")) &&
    is.list(attr(x, "metadata"))

  nms <- names(x)
  has_internal_signature <-
    all(c(".weight", ".sample_id", ".stage") %in% nms) &&
    length(stage_columns(nms, "weight")) > 0L &&
    length(stage_columns(nms, "fpc")) > 0L

  has_provenance || has_internal_signature
}

#' Columns whose values the stored design depends on
#' @noRd
protected_sample_cols <- function(data, design, stages_executed) {
  internal <- samplyr_internal_cols(data)
  design_vars <- character(0)
  for (i in stages_executed) {
    stage_spec <- design$stages[[i]]
    if (!is_null(stage_spec$strata)) {
      design_vars <- c(
        design_vars,
        stage_spec$strata$vars,
        stage_spec$strata$variance_strata
      )
    }
    if (!is_null(stage_spec$clusters)) {
      design_vars <- c(design_vars, stage_spec$clusters$vars)
    }
  }
  unique(c(internal, intersect(unique(design_vars), names(data))))
}

#' Order-invariant hash of the protected columns
#'
#' Rows are sorted on every protected column first. `.sample_id` alone is not
#' a key because expanded rows of cluster-final stages repeat it.
#' @noRd
protected_values_hash <- function(data, cols) {
  vals <- lapply(cols, function(col) data[[col]])
  if (nrow(data) > 1L) {
    keys <- unlist(lapply(vals, sort_keys), recursive = FALSE)
    ord <- do.call(order, c(unname(keys), list(method = "radix")))
    vals <- lapply(vals, function(v) v[ord])
  }
  vals <- lapply(vals, hash_ready)
  names(vals) <- cols
  rlang::hash(vals)
}

#' Whether a sample's rows remain in their execution order
#' @noRd
sample_order_intact <- function(x) {
  ids <- x[[".sample_id"]]
  !is_null(ids) && !anyNA(ids) && !is.unsorted(ids, strictly = TRUE)
}

#' Integrity record for an executed sample
#'
#' Authoritative over the per-operation marks, which many table operations
#' bypass. `check_sample_unmodified()` recomputes it.
#' @noRd
sample_integrity_record <- function(data, design, stages_executed) {
  cols <- protected_sample_cols(data, design, stages_executed)
  list(
    n_rows = nrow(data),
    cols = cols,
    hash = protected_values_hash(data, cols),
    col_hashes = integrity_column_hashes(data, cols),
    value_hashes = sample_value_hashes(data, setdiff(names(data), cols))
  )
}

#' One hash per sample column, rows in `.sample_id` order
#'
#' Kept in memory only, like `col_hashes`. Taken over the columns the
#' integrity record does not protect and samplyr did not add, which are
#' the ones a user may edit freely. The hashes show which of them still have
#' the values set at execution, so `joint_expectation()` matches units on
#' those columns only. `.sample_id` is unchanged by a reordering, so the
#' hashes do not depend on the row order.
#' A factor is read by its labels, so dropping unused levels changes
#' nothing. `NULL` without a usable `.sample_id`.
#' @noRd
sample_value_hashes <- function(data, cols) {
  ids <- data$.sample_id
  if (is_null(ids) || anyNA(ids) || anyDuplicated(ids) > 0L) {
    return(NULL)
  }
  cols <- cols[!is_samplyr_column(cols)]
  ord <- order(ids)
  vapply(
    stats::setNames(cols, cols),
    function(col) {
      v <- vctrs::vec_slice(data[[col]], ord)
      rlang::hash(hash_ready(if (is.factor(v)) as.character(v) else v))
    },
    character(1)
  )
}

#' Sample columns whose values changed since execution
#'
#' Compared column by column with the hashes taken at execution, over the
#' columns those hashes cover. An added column has no hash and counts as
#' changed. `NULL` when the record does not determine it: a sample without
#' these hashes, rows added or removed, or no `.sample_id`.
#' @noRd
sample_changed_columns <- function(x) {
  integrity <- attr(x, "metadata")$integrity
  recorded <- integrity$value_hashes
  if (is_null(recorded) || nrow(x) != integrity$n_rows) {
    return(NULL)
  }
  df <- as.data.frame(x)
  now <- sample_value_hashes(df, setdiff(names(df), integrity$cols))
  if (is_null(now)) {
    return(NULL)
  }
  names(now)[is.na(recorded[names(now)]) | recorded[names(now)] != now]
}

#' One hash per protected column, reading a factor by its labels
#'
#' Kept in memory only, to name the changed column. Files have `hash` only.
#' @noRd
integrity_column_hashes <- function(data, cols) {
  vals <- lapply(cols, function(col) {
    v <- data[[col]]
    if (is.factor(v)) as.character(v) else v
  })
  if (nrow(data) > 1L) {
    keys <- unlist(lapply(vals, sort_keys), recursive = FALSE)
    ord <- do.call(order, c(unname(keys), list(method = "radix")))
    vals <- lapply(vals, function(v) v[ord])
  }
  stats::setNames(
    vapply(vals, function(v) rlang::hash(hash_ready(v)), character(1)),
    cols
  )
}

#' Reserved columns of a sample that its integrity record does not list
#' @noRd
integrity_added_columns <- function(x, integrity) {
  setdiff(samplyr_internal_cols(x), integrity$cols)
}

#' The protected columns a sample no longer matches its record on
#' @noRd
integrity_changed_columns <- function(x, integrity) {
  missing <- setdiff(integrity$cols, names(x))
  if (
    length(missing) > 0L ||
      nrow(x) != integrity$n_rows ||
      is_null(integrity$col_hashes)
  ) {
    return(missing)
  }
  now <- integrity_column_hashes(x, integrity$cols)
  integrity$cols[now != integrity$col_hashes[integrity$cols]]
}

#' Keep only the fields a file records
#' @noRd
integrity_for_file <- function(integrity) {
  if (is_null(integrity)) {
    return(NULL)
  }
  integrity[c("n_rows", "cols", "hash")]
}

#' Per-replicate hashes for the complete-replicate exemption
#' @noRd
replicate_integrity_hashes <- function(
  data,
  cols,
  rep_ids,
  rows = replicate_row_locations(data$.replicate, rep_ids)
) {
  hashes <- lapply(rows, function(i) {
    protected_values_hash(data[i, cols, drop = FALSE], cols)
  })
  setNames(hashes, as.character(rep_ids))
}

#' Row locations of each replicate, found in one pass
#'
#' Element `k` equals `seq_along(replicate)[replicate == rep_ids[k]]`, so a
#' missing id gives an `NA` location in every replicate, as subsetting by
#' `==` does.
#' @noRd
replicate_row_locations <- function(replicate, rep_ids) {
  group <- match(replicate, rep_ids, incomparables = NA)
  rows <- unname(split(
    seq_along(replicate),
    factor(group, levels = seq_along(rep_ids))
  ))
  missing <- which(is.na(replicate))
  if (length(missing) > 0L) {
    rows <- lapply(rows, function(r) {
      r <- sort(c(r, missing))
      r[r %in% missing] <- NA_integer_
      r
    })
  }
  rows
}

#' Compare a sample against its stored integrity record
#'
#' @return "ok", or the failure kind "columns", "rows" or "values".
#' @noRd
verify_sample_integrity <- function(x, integrity) {
  if (!all(integrity$cols %in% names(x))) {
    return("columns")
  }
  # A reserved column the record does not list was written after execution.
  if (length(integrity_added_columns(x, integrity)) > 0L) {
    return("columns")
  }
  if (nrow(x) != integrity$n_rows) {
    return("rows")
  }
  if (
    !identical(protected_values_hash(x, integrity$cols), integrity$hash) &&
      (is_null(integrity$col_hashes) ||
        length(integrity_changed_columns(x, integrity)) > 0L)
  ) {
    return("values")
  }
  "ok"
}

#' Apply integrity-derived modification marks to a tbl_sample
#'
#' Keeps as_tbl_sample() from laundering a stripped-and-restored object.
#' @noRd
apply_integrity_marks <- function(x) {
  integrity <- attr(x, "metadata")$integrity
  if (is_null(integrity)) {
    return(x)
  }
  status <- verify_sample_integrity(x, integrity)
  if (!identical(status, "ok") && !is_complete_replicate(x)) {
    x <- mark_sample_modified(x, status)
  }
  x
}

#' Record a post-execution modification on a tbl_sample
#'
#' `what` is "rows", "columns" or "values", accumulated in `metadata$modified`.
#' @noRd
mark_sample_modified <- function(x, what) {
  meta <- attr(x, "metadata") %||% list()
  meta$modified <- union(meta$modified, what)
  attr(x, "metadata") <- meta
  x
}

#' Logged modifications written directly to metadata$modified
#' @noRd
sample_logged_modifications <- function(x) {
  attr(x, "metadata")$modified %||% character(0)
}

#' Modifications recorded or detected by integrity verification on a tbl_sample
#' @return Character vector, subset of c("rows", "columns", "values").
#' @noRd
sample_modifications <- function(x) {
  mods <- sample_logged_modifications(x)
  if (length(mods) > 0L) {
    return(mods)
  }
  integrity <- attr(x, "metadata")$integrity
  if (is_null(integrity)) {
    return(mods)
  }
  status <- verify_sample_integrity(x, integrity)
  if (identical(status, "ok") || is_complete_replicate(x)) {
    return(character(0))
  }
  status
}

#' Modifications a print or a summary reports
#'
#' An entire replicate kept with `filter(.replicate == r)` is not an edit.
#' Once `extracted_from` is recorded, a later edit is reported as on any
#' sample.
#' @noRd
displayed_modifications <- function(x) {
  mods <- sample_modifications(x)
  if (
    identical(mods, "rows") &&
      is_null(attr(x, "metadata")$extracted_from) &&
      !is_null(extracted_replicate_id(x))
  ) {
    return(character(0))
  }
  mods
}

#' Integrity-aware realization status of a tbl_sample
#'
#' When present, the integrity record determines the status, regardless of
#' the marks. One complete replicate counts as intact. Without a record the
#' marks determine it. A stage continuation of a modified sample is modified
#' too: its own record is verified, but its weights include the parent's
#' change. `inherited` names
#' that change.
#' @return list(ok, mods, inherited), mods joining the marks and the
#'   integrity failure.
#' @noRd
sample_realization_status <- function(x) {
  mods <- sample_logged_modifications(x)
  meta <- attr(x, "metadata")
  integrity <- meta$integrity
  parent <- meta$continued_from
  inherited <- if (isTRUE(parent$realization_modified)) {
    parent$realization_changes %||% "rows"
  } else {
    character(0)
  }
  status_of <- function(mods) {
    list(
      ok = length(mods) == 0L && length(inherited) == 0L,
      mods = mods,
      inherited = inherited
    )
  }

  if (!is_null(integrity)) {
    status <- verify_sample_integrity(x, integrity)
    if (identical(status, "ok") || is_complete_replicate(x)) {
      return(status_of(character(0)))
    }
    return(status_of(union(mods, status)))
  }

  if (
    length(mods) == 0 ||
      (identical(mods, "rows") && is_complete_replicate(x))
  ) {
    return(status_of(character(0)))
  }
  status_of(mods)
}

#' Stop with an error for an occasion, whose joint probabilities are not built
#'
#' First-order probabilities are exact and [as_svydesign()] exports the
#' occasion. The second-order joint is not built.
#' @noRd
check_no_materialized_occasion <- function(x, fn_name, call = caller_env()) {
  occasion <- sample_occasion(x)
  if (is_null(occasion)) {
    return(invisible(NULL))
  }
  realized <- sample_occasion_phrase(x)
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not accept an occasion returned by
       {.code execute(master, period = )}.",
      "x" = "This sample contains {realized}, which is an activation of the
             panels of a master and not a separate selection.",
      "i" = "For the overlap of two occasions, call {.fn joint_expectation}
             on the master, which also accepts occasions not returned yet:
             {.code joint_expectation(master, period = , subround = )}.",
      "i" = "For the joint probabilities of the master, call
             {.code joint_expectation(master, frame)}."
    ),
    class = "samplyr_error_occasion_joint_unsupported",
    call = call
  )
}

#' Check that a tbl_sample still matches its executed realization
#'
#' @param provisional_ok Whether an occasion of a master still being drawn is
#'   accepted, for a route that reads only the occasion's own rows.
#' @noRd
check_sample_unmodified <- function(
  x,
  fn_name,
  provisional_ok = FALSE,
  call = caller_env()
) {
  if (!provisional_ok) {
    check_occasion_not_provisional(x, fn_name, call = call)
  }
  status <- sample_realization_status(x)
  if (status$ok) {
    return(invisible(NULL))
  }
  mods <- status$mods
  integrity <- attr(x, "metadata")$integrity
  changed <- if (is_null(integrity)) {
    character(0)
  } else {
    integrity_changed_columns(x, integrity)
  }

  bullets <- character(0)
  added <- character(0)
  if ("rows" %in% mods) {
    bullets <- c(
      bullets,
      "x" = "Rows were removed, added, or duplicated after {.fn execute}."
    )
  }
  if ("columns" %in% mods) {
    gone <- intersect(changed, setdiff(integrity$cols, names(x)))
    added <- if (is_null(integrity)) {
      character(0)
    } else {
      integrity_added_columns(x, integrity)
    }
    if (length(added) > 0L) {
      bullets <- c(
        bullets,
        "x" = cli_literal(cli::format_inline(
          "{.field {added}} {?was/were} added after {.fn execute}, and
           samplyr reserves {?its name/their names} for the columns it
           writes."
        ))
      )
    }
    if (length(gone) > 0L) {
      bullets <- c(
        bullets,
        "x" = cli_literal(cli::format_inline(
          "{.field {gone}} {?was/were} dropped or renamed after {.fn execute}."
        ))
      )
    } else if (
      length(added) == 0L && !("values" %in% mods && length(changed) > 0L)
    ) {
      # An overwrite is named by the values bullet below.
      bullets <- c(
        bullets,
        "x" = "Internal design columns (e.g. {.field .weight}, {.field .fpc_*}) or design-referenced strata/cluster columns were overwritten, dropped or renamed after {.fn execute}."
      )
    }
  }
  if ("values" %in% mods) {
    bullets <- c(
      bullets,
      "x" = if (length(changed) > 0L) {
        cli_literal(cli::format_inline(
          "The values of {.field {changed}} no longer match the executed realization."
        ))
      } else {
        "Protected values (weights, design metadata, or strata/cluster identifiers) no longer match the executed realization."
      }
    )
  }

  if (length(status$inherited) > 0L) {
    bullets <- c(
      bullets,
      "x" = cli_literal(cli::format_inline(
        "It continues a sample whose {.field {status$inherited}} changed after
       {.fn execute}, and its weights include that change."
      ))
    )
  }
  weights_only <- identical(changed, ".weight") && !"rows" %in% mods
  # Do not advise operations that also reject transformed samples.
  advice <- if (identical(sample_weight_contract(x), "shared")) {
    c(
      "i" = "This sample's weights were shared with a linked target population, and the recorded transformation addresses its rows by position.",
      "i" = "Share weights again from the source sample rather than repairing this one: {.code share_weights(source, ...)}."
    )
  } else if (length(mods) == 0L) {
    c(
      "i" = "Continue the sample as executed, from a listing of every selected unit: {.code execute(sample, listing)}.",
      "i" = "For domain (subpopulation) analysis, convert the full sample first, then subset the design: {.code subset(as_svydesign(full_sample), condition)}."
    )
  } else if (identical(fn_name, "varcomp")) {
    c(
      "i" = "To estimate the components from part of the sample, pass its rows to {.fn svyplan::varcomp} with their first-stage shares in {.arg prob} and, when elements were subsampled within PSUs, the weights below stage 1 in {.arg weights}."
    )
  } else if (
    weights_only &&
      fn_name %in% c("as_svydesign", "as_svrepdesign")
  ) {
    c(
      "i" = "Weights adjusted for nonresponse or calibrated belong on the exported design. Export the sample as executed, then adjust the design, for instance with {.fn survey::calibrate} or {.fn survey::postStratify}."
    )
  } else {
    c(
      "i" = "For domain (subpopulation) analysis, convert the full sample first, then subset the design: {.code subset(as_svydesign(full_sample), condition)}, or with srvyr: {.code as_survey_design(full_sample) |> filter(condition)}.",
      "i" = "To subsample an executed sample, run a second phase: {.code sampling_design() |> draw(...) |> execute(full_sample)}."
    )
  }

  # A variance stratum column added by the user is declared on the design.
  if (length(stage_columns(added, "variance_stratum")) > 0L) {
    advice <- c(
      "i" = "To collapse strata for the variance, declare the variance
             strata before the draw with
             {.code stratify_by(variance_strata = )} and execute the design
             again.",
      advice
    )
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} requires a sample that still matches its executed design.",
      bullets,
      advice
    ),
    class = "samplyr_error_modified_sample",
    call = call
  )
}

#' Stop with an error for a later phase whose previous phase no longer
#' matches its execution
#'
#' For the two-phase export, and for every route that composes the phases,
#' the previous phase's rows are read as the entire first phase. With rows
#' removed after its execution, that phase has other probabilities and
#' another variance, which no such route represents. With random groups
#' only replicate totals are read, so this check does not apply.
#' @noRd
check_prev_phase_unmodified <- function(x, fn_name, call = caller_env()) {
  prev <- get_prev_phase(x)$sample
  if (!is_tbl_sample(prev)) {
    return(invisible(NULL))
  }
  status <- sample_realization_status(prev)
  if (status$ok) {
    return(invisible(NULL))
  }
  mods <- union(status$mods, status$inherited)
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot export a phase drawn from a modified sample.",
      "x" = "The previous phase was modified after {.fn execute}
             ({.field {mods}} changed).",
      "i" = "The export reads that phase's rows as the whole first phase, so
             removed rows would give it other probabilities and another
             variance.",
      "i" = "To subsample some units of phase 1, such as the eligible ones,
             draw phase 2 from phase 1 as executed with the screening
             variable as a phase-2 stratum, then subset the exported design.",
      "i" = "Replicates of the whole design, each phase 1 modified the same
             way, still export with {.code type = \"random_groups\"}."
    ),
    class = "samplyr_error_modified_sample",
    call = call
  )
}

#' What kind of weight a sample's `.weight` column contains
#'
#' Callers use this rather than test the metadata, so a new kind of
#' transformation requires one change here.
#'
#' @return `"design"` for Horvitz-Thompson or Hansen-Hurwitz design weights,
#'   `"shared"` for estimation weights from a recorded transformation.
#' @noRd
sample_weight_contract <- function(x) {
  if (is_null(attr(x, "metadata")$weight_share)) {
    "design"
  } else {
    "shared"
  }
}

#' Reject a list whose reserve is not finalized
#'
#' `.weight` at a reserve stage describes the selection of the entire list,
#' main sample and reserve together. The weights of an analysis come from
#' the units worked in the field and their outcomes. An occasion of a
#' reserve master is also rejected at export, finalized or not.
#' @param action What `fn_name` would do with the sample, completing
#'   "cannot ... a sample".
#' @noRd
check_reserve_settled <- function(
  x,
  fn_name,
  action = "export",
  call = caller_env()
) {
  if (identical(action, "export")) {
    check_reserve_occasion(x, fn_name, call = call)
  }
  stages <- unsettled_reserve_stages(x)
  if (length(stages) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot {action} a sample whose reserve is not
       finalized.",
      "x" = "{cli::qty(length(stages))}At stage{?s} {stages}, {.field .weight}
             describes the selection of the whole list, main sample and
             reserve together.",
      "i" = "Finalize the reserve with
             {.code execute(sample, response_status = col)} to compute the
             weights of the respondents."
    ),
    class = "samplyr_error_reserve_unsettled",
    call = call
  )
}

#' The reserve settlement record of a sample, or `NULL` when none is
#' finalized
#' @noRd
sample_reserve_settlement <- function(x) {
  attr(x, "metadata")$reserve_settlement
}

#' The disposition records of a sample, one per recorded stage, by stage
#' @noRd
sample_dispositions <- function(x) {
  attr(x, "metadata")$dispositions
}

#' Does a sample, or one of its earlier phases, contain recorded units?
#' @noRd
holds_dispositions <- function(x) {
  if (length(sample_dispositions(x)) > 0L) {
    return(TRUE)
  }
  prev <- sample_prev_phase(x)$sample
  is_tbl_sample(prev) && holds_dispositions(prev)
}

#' Does a sample, or one of its earlier phases, contain a unit not fielded?
#'
#' A record whose units were all fielded changes nothing about the sample,
#' which is then exported by the ordinary route. A record without its units
#' is read as containing some.
#' @noRd
holds_unfielded_units <- function(x) {
  held <- vapply(
    sample_dispositions(x),
    function(r) is_null(r$units$rows) || nrow(r$units$rows) > 0L,
    logical(1)
  )
  if (any(held)) {
    return(TRUE)
  }
  prev <- sample_prev_phase(x)$sample
  is_tbl_sample(prev) && holds_unfielded_units(prev)
}

#' Records kept by a continuation, marked `carried`
#' @noRd
carry_dispositions <- function(records) {
  if (length(records) == 0L) {
    return(NULL)
  }
  lapply(records, function(r) utils::modifyList(r, list(carried = TRUE)))
}

#' Copy the records of a parent into the stack of its replicates
#'
#' Units are recorded and reserves finalized in one replicate only, so every
#' record of a parent is shared by all the replicates drawn from it.
#' @noRd
carry_replicated_records <- function(result, parent) {
  meta <- attr(result, "metadata")
  meta$dispositions <- carry_dispositions(
    drop_replaced_columns(
      sample_dispositions(parent),
      as.data.frame(parent),
      as.data.frame(result),
      get_design(parent)
    )
  )
  settlement <- sample_reserve_settlement(parent)
  if (!is_null(settlement)) {
    meta$reserve_settlement <- utils::modifyList(
      settlement,
      list(carried = TRUE)
    )
  }
  attr(result, "metadata") <- meta
  result
}

#' Does a sample, or one of its earlier phases, have a finalized reserve?
#' @noRd
holds_settled_reserve <- function(x) {
  if (!is_null(sample_reserve_settlement(x))) {
    return(TRUE)
  }
  prev <- sample_prev_phase(x)$sample
  is_tbl_sample(prev) && holds_settled_reserve(prev)
}

#' Stop with an error for an occasion of a master with a reserve, finalized
#' or not
#'
#' An occasion has no separate `settlement`, and a finalized reserve is
#' exported only from the sample in which it was finalized.
#' @noRd
check_reserve_occasion <- function(x, fn_name, call = caller_env()) {
  if (is_null(sample_occasion(x))) {
    return(invisible(NULL))
  }
  design <- get_design(x)
  stages <- Filter(
    function(k) {
      !is_null(design$stages[[k]]$draw_spec$reserve)
    },
    get_stages_executed(x)
  )
  if (length(stages) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot export an occasion of a master that draws a
       reserve.",
      "x" = "{cli::qty(length(stages))}Stage{?s} {stages}
             {cli::qty(length(stages))}{?has/have} a main sample and a
             reserve.",
      "i" = "A reserve is exported by ultimate clusters from the sample
             finalized with fieldwork outcomes. Finalize the master with
             {.code execute(master, response_status = col)} and export the
             result."
    ),
    class = "samplyr_error_reserve_full_export",
    call = call
  )
}

#' The stages of a sample, and of its earlier phases, with a reserve that is
#' not finalized
#' @noRd
unsettled_reserve_stages <- function(x) {
  stages <- get_stages_executed(x)
  design <- get_design(x)
  listed <- stages[vapply(
    stages,
    function(k) !is_null(design$stages[[k]]$draw_spec$reserve),
    logical(1)
  )]
  if (!is_null(sample_reserve_settlement(x))) {
    listed <- integer(0)
  }
  prev <- sample_prev_phase(x)$sample
  if (is_tbl_sample(prev)) {
    listed <- c(listed, unsettled_reserve_stages(prev))
  }
  unique(listed)
}
