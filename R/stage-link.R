# Stage transitions use declared ancestry rather than shared columns.

#' Render compound keys as the user's values for a message
#'
#' Users see their own column values, never an internal key encoding. Every
#' key is returned, and a message bounds the list with `format_pool_sample()`.
#' @noRd
format_key_preview <- function(keys) {
  # apply() would pad numbers to a common width.
  do.call(paste, c(lapply(unname(as.list(keys)), value_text), sep = "/"))
}

#' Require the full declared ancestry on both sides of a transition
#' @noRd
check_parent_vars_present <- function(
  frame,
  previous_sample,
  parent_vars,
  design,
  stage_idx,
  frame_index,
  frame_label,
  call = caller_env()
) {
  missing_frame <- setdiff(parent_vars, names(frame))
  if (length(missing_frame) > 0) {
    abort_samplyr(
      c(
        "{frame_token(frame_index, frame_label)}, used for
         {stage_token(design, stage_idx)}, is missing
         {.field {missing_frame}}.",
        "x" = "Linking a stage to the units its parent selected needs the
               complete ancestry: {.field {parent_vars}}.",
        "i" = "Add the missing ancestry to the frame, or supply a frame that
               already carries the parent identifiers."
      ),
      class = "samplyr_error_frame_missing_ancestry",
      call = call
    )
  }

  missing_sample <- setdiff(parent_vars, names(previous_sample))
  if (length(missing_sample) > 0) {
    abort_samplyr(
      c(
        "The sample being continued is missing {.field {missing_sample}}.",
        "x" = "{stage_token(design, stage_idx)} links through
               {.field {parent_vars}}, which the previous stages should have
               carried.",
        "i" = "This usually means the sample was modified after execution."
      ),
      class = "samplyr_error_frame_missing_ancestry",
      call = call
    )
  }
  invisible(NULL)
}

#' Refuse ancestry that cannot be joined without a lossy conversion
#' @noRd
check_parent_key_types <- function(
  frame,
  previous_sample,
  parent_vars,
  design,
  stage_idx,
  frame_index,
  frame_label,
  call = caller_env()
) {
  for (var in parent_vars) {
    compatible <- tryCatch(
      {
        vctrs::vec_ptype2(frame[[var]], previous_sample[[var]])
        TRUE
      },
      error = function(e) FALSE
    )
    if (compatible) {
      next
    }
    frame_type <- vctrs::vec_ptype_full(frame[[var]])
    sample_type <- vctrs::vec_ptype_full(previous_sample[[var]])
    abort_samplyr(
      c(
        "{.field {var}} cannot link {frame_token(frame_index, frame_label)}
         to the selected units.",
        "x" = "The frame holds {.cls {frame_type}} and the sample holds
               {.cls {sample_type}}.",
        "i" = "Give the parent identifier the same type in both tables."
      ),
      class = "samplyr_error_frame_key_type",
      call = call
    )
  }
  invisible(NULL)
}

#' Refuse ancestry two registers cannot be joined on
#'
#' The preflight counterpart of `check_parent_key_types()`. No sample exists
#' yet, so each ancestry column is compared against the nearest earlier
#' register that supplies it, which is the register the linkage will match
#' against once the earlier stage has drawn.
#' @noRd
check_register_key_types <- function(design, schedule, call = caller_env()) {
  entries <- schedule$entries
  if (length(entries) < 2L) {
    return(invisible(NULL))
  }

  for (i in seq_along(entries)[-1]) {
    child <- entries[[i]]
    parent_vars <- collect_ancestor_cluster_vars(design, child$stage)
    for (var in parent_vars) {
      donor <- NULL
      for (j in rev(seq_len(i - 1L))) {
        if (var %in% names(entries[[j]]$frame)) {
          donor <- entries[[j]]
          break
        }
      }
      if (
        is_null(donor) ||
          identical(donor$frame_index, child$frame_index) ||
          !var %in% names(child$frame)
      ) {
        next
      }
      compatible <- tryCatch(
        {
          vctrs::vec_ptype2(child$frame[[var]], donor$frame[[var]])
          TRUE
        },
        error = function(e) FALSE
      )
      if (compatible) {
        next
      }
      child_type <- vctrs::vec_ptype_full(child$frame[[var]])
      donor_type <- vctrs::vec_ptype_full(donor$frame[[var]])
      abort_samplyr(
        c(
          "{.field {var}} cannot link
           {frame_token(child$frame_index, child$frame_label)} to
           {frame_token(donor$frame_index, donor$frame_label)}.",
          "x" = "One holds {.cls {child_type}} and the other holds
                 {.cls {donor_type}}.",
          "i" = "Give the parent identifier the same type in both tables."
        ),
        class = "samplyr_error_frame_key_type",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Report ancestry that names no parent
#'
#' Not an execution rule. A row with a missing parent key cannot match a
#' complete selected key, so execution filters it out like any other unrelated
#' row. If it was the only row representing a selected parent, the coverage
#' check reports that instead. Supplying several frames says nothing about the
#' granularity of their rows, so it cannot be grounds for rejecting them.
#'
#' This is the primitive behind the strict `validate_frame()` preflight, where
#' the user has asked for the frames to be checked rather than sampled.
#' @noRd
check_parent_key_na <- function(
  frame,
  parent_vars,
  design,
  stage_idx,
  frame_index,
  frame_label,
  call = caller_env()
) {
  for (var in parent_vars) {
    n_missing <- sum(is.na(frame[[var]]))
    if (n_missing == 0) {
      next
    }
    abort_samplyr(
      c(
        "{frame_token(frame_index, frame_label)}, used for
         {stage_token(design, stage_idx)}, has {n_missing} row{?s} with a
         missing {.field {var}}.",
        "x" = "A row with no parent identifier belongs to no selected unit.",
        "i" = "Drop those rows or fill in the parent identifier."
      ),
      class = "samplyr_error_frame_ancestry_na",
      call = call
    )
  }
  invisible(NULL)
}

#' Rows whose key columns are all present under their class's `is.na()`
#'
#' `vctrs::vec_match()`, `stats::complete.cases()` and dplyr joins read the
#' stored value, so they miss a code a class declares missing, such as one of
#' haven's `labelled_spss`. Returns `NULL` when every row is complete, so the
#' common case allocates nothing.
#' @noRd
complete_key_rows <- function(frame, vars) {
  keep <- NULL
  for (v in vars) {
    col <- frame[[v]]
    if (anyNA(col)) {
      ok <- !is.na(col)
      keep <- if (is_null(keep)) ok else keep & ok
    }
  }
  keep
}

#' The rows of `frame` with complete keys, or `frame` itself
#' @noRd
slice_complete_keys <- function(frame, vars) {
  keep <- complete_key_rows(frame, vars)
  if (is_null(keep)) frame else vctrs::vec_slice(frame, keep)
}

#' For each row of `frame`, the first row of `previous_sample` with its key
#'
#' Only complete keys on both sides take part, so a row whose parent id is
#' missing matches no parent, whatever value it stores.
#' @noRd
match_complete_parents <- function(frame, previous_sample, parent_vars) {
  frame_ok <- complete_key_rows(frame, parent_vars)
  prev_ok <- complete_key_rows(previous_sample, parent_vars)
  prev_keys <- previous_sample[, parent_vars, drop = FALSE]
  if (!is_null(prev_ok)) {
    prev_keys <- vctrs::vec_slice(prev_keys, prev_ok)
  }
  parent_row <- vctrs::vec_match(frame[, parent_vars, drop = FALSE], prev_keys)
  if (!is_null(prev_ok)) {
    parent_row <- which(prev_ok)[parent_row]
  }
  if (!is_null(frame_ok)) {
    parent_row[!frame_ok] <- NA_integer_
  }
  parent_row
}

#' @noRd
distinct_parent_units <- function(frame, parent_vars) {
  units <- vctrs::vec_slice(
    frame[, parent_vars, drop = FALSE],
    unique_key_loc(frame, parent_vars)
  )
  # A class declares missing by value, so filtering the distinct keys is exact.
  slice_complete_keys(units, parent_vars)
}

#' Require every selected parent to have an eligible population
#'
#' `drawn` is FALSE when the parents are every unit the previous stage can
#' select, as a check before drawing reads them.
#' @noRd
check_realized_parent_coverage <- function(
  frame,
  previous_sample,
  parent_vars,
  design,
  stage_idx,
  frame_index,
  frame_label,
  drawn = TRUE,
  call = caller_env()
) {
  # Collapse WR multiplicity before checking population coverage.
  selected <- unique(previous_sample[, parent_vars, drop = FALSE])
  # The frame is the same in every replicate. Its units are not.
  available <- memo_call(
    paste0("parent_units_", stage_idx),
    distinct_parent_units,
    frame,
    parent_vars
  )
  missing <- dplyr::anti_join(selected, available, by = parent_vars)

  if (nrow(missing) == 0) {
    return(invisible(missing))
  }

  # An empty pool contributes zero to every total.
  on_empty <- design$stages[[stage_idx]]$draw_spec$on_empty %||% "error"
  if (identical(on_empty, "warn")) {
    signal_selection_event(
      "empty_parent",
      pool_keys = unique(path_labels(
        missing,
        parent_vars,
        ancestor_cluster_levels(design, stage_idx)
      )),
      n_empty = nrow(missing),
      n_pools = nrow(selected),
      stage = stage_idx
    )
  }
  if (!identical(on_empty, "error")) {
    return(invisible(missing))
  }

  preview <- format_key_preview(missing)
  frame_name <- frame_token(frame_index, frame_label)
  abort_samplyr(
    c(
      if (drawn) {
        "{nrow(missing)} unit{?s} selected at the previous stage
         {?has/have} no rows in {frame_name}."
      } else {
        "{nrow(missing)} unit{?s} the previous stage can select
         {?has/have} no rows in {frame_name}."
      },
      "x" = "{stage_token(design, stage_idx)} cannot sample within
             {format_pool_sample(preview)}.",
      "i" = "Keyed on {.field {parent_vars}}.",
      "i" = if (drawn) {
        "Every selected unit needs an eligible population in the next
         frame. Extra rows for unselected units are allowed and are
         filtered out."
      } else {
        "Nothing is drawn yet, so every unit the previous stage can select
         needs an eligible population in the next frame."
      },
      "i" = "If a unit can have no eligible members, such as a
             household with no eligible person, set {.code on_empty =
             \"warn\"} or {.code \"silent\"} in this stage's {.fn draw}.
             The unit then contributes zero.",
      "i" = if (drawn) {
        "To continue a sample an earlier call drew, declare the design
         again with that setting and execute the earlier stages with the
         seed they were drawn with, which selects the same units."
      },
      "i" = if (drawn) {
        "If a unit was not fielded, such as an EA that could not be
         reached, execute up to its stage, record its code with
         {.code execute(sample, response_status = col, unit_size = size)},
         then continue from the recorded sample."
      }
    ),
    class = "samplyr_error_frame_missing_parent",
    call = call
  )
}

#' Measures of size of completed stages, kept on a continued sample
#'
#' A one-frame execution keeps every frame column, so its sample carries what
#' each stage's inclusion probabilities were computed from. A continuation
#' carries these too. Unlike strata, they are not exempt from the frame
#' preflight, so an earlier stage's measure never stands in for a variable
#' this stage selects on.
#' @noRd
prior_stage_mos_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- unlist(lapply(
    design$stages[seq_len(stage_idx - 1L)],
    function(spec) spec$draw_spec$mos
  ))
  setdiff(unique(vars), prior_design_carry_vars(design, stage_idx))
}

#' Columns of a register that hold one value per unit
#'
#' Judged on every row of the register, so the columns carried below a
#' stage depend on the design and the frames, not on the units drawn. The
#' units are grouped once and each column is compared with its value on the
#' first row of its unit. A register with one row per unit carries every
#' column. Generated columns, starting with a dot, and the columns in
#' `skip` are left out.
#' @noRd
register_unit_columns <- function(register, unit_vars, skip = character(0)) {
  vars <- setdiff(names(register), c(unit_vars, skip))
  vars <- vars[!startsWith(vars, ".")]
  if (
    length(vars) == 0L ||
      nrow(register) == 0L ||
      !all(unit_vars %in% names(register))
  ) {
    return(character(0))
  }
  group <- vctrs::vec_group_id(register[unit_vars])
  n_units <- attr(group, "n")
  if (n_units == nrow(register)) {
    return(vars)
  }
  first <- match(seq_len(n_units), group)[group]
  same <- vapply(
    vars,
    function(v) {
      x <- register[[v]]
      all(vctrs::vec_equal(x, vctrs::vec_slice(x, first), na_equal = TRUE))
    },
    logical(1)
  )
  vars[same]
}

#' The unit columns of each clustered register of a schedule
#'
#' Run once per call, before any replicate, since it reads the registers
#' alone. A register followed by another in the call judges only the
#' columns that one lacks, and none when it is the same frame.
#' @noRd
schedule_unit_columns <- function(schedule, design) {
  entries <- schedule$entries
  n_stages <- length(design$stages)
  for (i in seq_along(entries)) {
    stage <- entries[[i]]$stage
    if (stage >= n_stages || is_null(design$stages[[stage]]$clusters)) {
      next
    }
    register <- entries[[i]]$frame
    if (!is.data.frame(register)) {
      next
    }
    following <- if (i < length(entries)) entries[[i + 1L]]
    if (
      !is_null(following) &&
        identical(following$frame_index, entries[[i]]$frame_index)
    ) {
      next
    }
    skip <- if (is.data.frame(following$frame)) names(following$frame)
    entries[[i]]$unit_columns <- register_unit_columns(
      as.data.frame(register),
      collect_ancestor_cluster_vars(design, stage + 1L),
      skip = skip %||% character(0)
    )
  }
  schedule$entries <- entries
  schedule
}

#' The unit columns a sample can carry onto the register of its next stage
#'
#' The register columns are those judged when the sample was drawn. A column
#' added to the sample since then exists on its rows alone, so it is judged
#' on every row of the sample, within `by` as well when given. A sample made
#' before the judgment was recorded carries nothing.
#' @noRd
sample_unit_columns <- function(sample, design, stage, by = character(0)) {
  record <- attr(sample, "metadata")$unit_columns
  if (!identical(record$stage, as.integer(stage))) {
    return(list(vars = character(0), judged = character(0)))
  }
  added <- register_unit_columns(
    as.data.frame(sample),
    c(by, collect_ancestor_cluster_vars(design, stage + 1L)),
    skip = record$judged
  )
  list(vars = union(record$vars, added), judged = record$judged)
}

#' A temporary column name no frame is using
#' @noRd
free_column_name <- function(frame, base) {
  free_name(names(frame), base)
}

#' `base`, or `base` followed by the first integer that avoids `taken`
#' @noRd
free_name <- function(taken, base) {
  name <- base
  i <- 1L
  while (name %in% taken) {
    name <- paste0(base, i)
    i <- i + 1L
  }
  name
}

#' Compare two columns without tripping over type or NA
#' @noRd
values_agree <- function(x, y) {
  tryCatch(
    {
      common <- vctrs::vec_cast_common(x, y)
      eq <- vctrs::vec_equal(common[[1]], common[[2]], na_equal = TRUE)
      # The cast can drop a class's declared missing codes.
      eq[xor(is.na(x), is.na(y))] <- FALSE
      eq
    },
    error = function(e) rep(FALSE, max(length(x), length(y)))
  )
}

#' Carry variables forward onto a linked frame by the resolved parent key
#'
#' The shared primitive behind two different carries: design variables of
#' completed stages, and identifiers of a previous phase. Both must be
#' functionally determined by the parent unit, both are joined by the exact
#' parent key rather than by whatever the two tables share, and in both a copy
#' already present in the lower frame is kept if it agrees and refused if it
#' does not, so no `.x`/`.y` pair can hide a disagreement.
#'
#' @param carry_vars Names to carry. What they mean is the caller's business.
#' @param keep_present `TRUE` leaves a name the lower frame already holds to
#'   that frame, unchecked, for a variable that may mean something else there.
#' @param same_rows `TRUE` when `frame` holds the rows of `previous_sample`.
#'   Every variable is then present and agrees with its parent's once it is
#'   constant within the parent, so only that is checked.
#' @param parent_row For each row of `frame`, the first row of
#'   `previous_sample` with its parent key, when the caller has matched them.
#' @noRd
carry_vars_by_parent <- function(
  frame,
  previous_sample,
  carry_vars,
  design,
  stage_idx,
  parent_vars,
  frame_index = 1L,
  frame_label = NULL,
  keep_present = FALSE,
  same_rows = FALSE,
  parent_row = NULL,
  call = caller_env()
) {
  carry_vars <- setdiff(carry_vars, parent_vars)
  carry_vars <- intersect(carry_vars, names(previous_sample))
  if (keep_present) {
    carry_vars <- setdiff(carry_vars, names(frame))
  }
  if (length(carry_vars) == 0) {
    return(frame)
  }
  # An empty frame still takes the carried columns, with their types.
  if (nrow(frame) == 0) {
    empty <- vctrs::vec_slice(previous_sample[carry_vars], integer(0))
    return(vctrs::vec_cbind(frame, empty))
  }

  # vec_unique() keeps first occurrences in order.
  loc <- unique_key_loc(previous_sample, c(parent_vars, carry_vars))
  lookup <- vctrs::vec_slice(
    previous_sample[, c(parent_vars, carry_vars), drop = FALSE],
    loc
  )

  # Parent variables must be invariant within parent.
  duplicated_parents <- duplicated(lookup[, parent_vars, drop = FALSE])
  if (any(duplicated_parents)) {
    offenders <- unique(lookup[duplicated_parents, parent_vars, drop = FALSE])
    abort_samplyr(
      c(
        "{.field {carry_vars}} does not have one value per selected unit.",
        "x" = "{stage_token(design, stage_idx)} would carry it forward by
               {.field {parent_vars}}, which needs one value per unit.",
        "i" = "Units with more than one value: {format_pool_sample(format_key_preview(offenders))}."
      ),
      class = "samplyr_error_frame_parent_conflict",
      call = call
    )
  }
  if (same_rows) {
    return(frame)
  }

  present <- intersect(carry_vars, names(frame))
  # A parent's first row is the lookup row of its key, which is unique.
  parent_row <- if (is_null(parent_row)) {
    vctrs::vec_match(
      frame[, parent_vars, drop = FALSE],
      lookup[, parent_vars, drop = FALSE]
    )
  } else {
    match(parent_row, loc)
  }
  for (var in present) {
    parent_value <- lookup[[var]][parent_row]
    # Remaining unmatched rows indicate linkage failure.
    disagree <- !values_agree(frame[[var]], parent_value)
    if (any(disagree)) {
      offenders <- unique(frame[disagree, parent_vars, drop = FALSE])
      abort_samplyr(
        c(
          "{.field {var}} in {frame_token(frame_index, frame_label)}
           disagrees with the value carried from the selected unit.",
          "x" = "One variable cannot hold two values for the same unit.",
          "i" = "Units that disagree: {format_pool_sample(format_key_preview(offenders))}.",
          "i" = "Drop the column from this frame to use the value the earlier
                 stage selected on."
        ),
        class = "samplyr_error_frame_parent_conflict",
        call = call
      )
    }
  }

  to_join <- setdiff(carry_vars, present)
  if (length(to_join) == 0) {
    return(frame)
  }

  # Keys take their common type, as a join would give them.
  for (var in parent_vars) {
    frame[[var]] <- vctrs::vec_cast(
      frame[[var]],
      vctrs::vec_ptype2(frame[[var]], lookup[[var]])
    )
  }
  for (var in to_join) {
    frame[[var]] <- vctrs::vec_slice(lookup[[var]], parent_row)
  }
  rownames(frame) <- NULL
  frame
}

#' Identifiers of the previous phase that later stages must keep
#'
#' Derived once from the phase this execution descends from. These are the
#' units phase 1 declared, which is what a two-phase export needs to match
#' phase-2 rows back into the phase-1 table. They belong to no stage of the
#' current design, so they are carried separately from its own variables.
#' @noRd
phase_link_vars_of <- function(prev_phase) {
  if (is_null(prev_phase) || is_null(prev_phase$design)) {
    return(character(0))
  }
  stages <- prev_phase$stages %||% seq_along(prev_phase$design$stages)
  vars <- character(0)
  for (stage_idx in stages) {
    spec <- prev_phase$design$stages[[stage_idx]]
    if (!is_null(spec$clusters)) {
      vars <- c(vars, spec$clusters$vars)
    }
  }
  unique(vars)
}

#' Require a previous phase's identifier to be constant within each unit
#'
#' Carrying the phase key by parent unit only makes sense if each unit belongs
#' to one phase-1 unit. This cannot be left to the carry itself: a clustered
#' stage that is not the last of its execution keeps one representative row per
#' cluster, so a key varying inside a cluster is already gone by the time a
#' later transition looks at the sample, and would be silently resolved to
#' whichever descendant row came first.
#' @noRd
check_phase_key_invariance <- function(
  schedule,
  design,
  phase_link_vars,
  prev_phase = NULL,
  call = caller_env()
) {
  if (length(phase_link_vars) == 0) {
    return(invisible(NULL))
  }

  # Refuse missing declared phase keys at the transition.
  if (!is_null(prev_phase) && !is_null(prev_phase$sample)) {
    absent <- setdiff(phase_link_vars, names(prev_phase$sample))
    if (length(absent) > 0) {
      abort_samplyr(
        c(
          "The previous phase no longer carries {.field {absent}}.",
          "x" = "Its design declared {.field {phase_link_vars}} as the units
                 it sampled, so the phases cannot be linked without it.",
          "i" = "This usually means the phase-1 sample was modified after
                 execution."
        ),
        class = "samplyr_error_phase_link_missing",
        call = call
      )
    }
  }

  for (entry in schedule$entries) {
    spec <- design$stages[[entry$stage]]
    # A previous phase's sample, as the new phase reads it.
    frame <- with_phase_carried_columns(entry$frame)
    if (is_null(spec$clusters) || !is.data.frame(frame)) {
      next
    }
    # Qualify local cluster IDs by full ancestry.
    unit_vars <- unique(c(
      collect_ancestor_cluster_vars(design, entry$stage),
      spec$clusters$vars
    ))
    if (!all(unit_vars %in% names(frame))) {
      next
    }
    keys <- setdiff(intersect(phase_link_vars, names(frame)), unit_vars)
    if (length(keys) == 0) {
      next
    }

    n_units <- nrow(unique(frame[, unit_vars, drop = FALSE]))
    for (var in keys) {
      n_combos <- nrow(unique(frame[, c(unit_vars, var), drop = FALSE]))
      if (n_combos == n_units) {
        next
      }
      if (stage_reads_phase1(frame, prev_phase)) {
        # The rows carry their own keys and positions, so a unit holding
        # several phase-1 units links. It must lie within one primary unit.
        check_phase2_unit_within_psu(
          frame,
          unit_vars,
          prev_phase,
          design,
          entry$stage,
          call = call
        )
        break
      }
      abort_samplyr(
        c(
          "{.field {var}} is not constant within
           {.field {unit_vars}} at {stage_token(design, entry$stage)}.",
          "x" = "It identifies the previous phase, so a unit that spans more
                 than one of its values cannot be linked back to one
                 phase-1 unit.",
          "i" = "This usually means the frame's hierarchy is broken, or that
                 the previous phase sampled units that cut across this
                 stage's."
        ),
        class = "samplyr_error_phase_key_ambiguous",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Does a stage read the previous phase's sample itself?
#'
#' Its rows are then the previous phase's rows, which carry their own
#' identifiers and the row positions that link the phases. A register of the
#' stage's own does not. The frame is the sample as supplied, or as
#' prepared for the new phase with its row positions.
#' @noRd
stage_reads_phase1 <- function(frame, prev_phase) {
  sample <- prev_phase$sample
  if (!is_tbl_sample(sample) || !is.data.frame(frame)) {
    return(FALSE)
  }
  if (phase_row_column(sample) %in% names(frame)) {
    return(TRUE)
  }
  # Rows and values, not the execution record, which a replay rebuilds.
  is_tbl_sample(frame) &&
    nrow(frame) == nrow(sample) &&
    identical(
      lapply(as.data.frame(frame), identity),
      lapply(as.data.frame(sample), identity)
    )
}

#' Refuse a phase-2 unit that spans primary units of the previous phase
#'
#' Phase 2 subsamples the previous phase's primary units, so a phase-2 unit
#' holds rows of one of them. Under a stage that can repeat a unit, each hit
#' is a primary unit of its own.
#' @noRd
check_phase2_unit_within_psu <- function(
  frame,
  unit_vars,
  prev_phase,
  design,
  stage_idx,
  call = caller_env()
) {
  design1 <- prev_phase$design
  first1 <- (prev_phase$stages %||% seq_along(design1$stages))[1]
  own_hit <- stage_column("draw", first1)
  carried_hit <- phase_draw_columns(prev_phase$sample)[own_hit]
  units1 <- intersect(design1$stages[[first1]]$clusters$vars, names(frame))
  # The prepared frame carries the hit number, the supplied sample its own.
  hit <- intersect(stats::na.omit(c(carried_hit, own_hit)), names(frame))[1]
  psu_vars <- c(units1, stats::na.omit(hit))
  if (length(psu_vars) == 0L) {
    return(invisible(NULL))
  }
  n_units <- nrow(unique(frame[, unit_vars, drop = FALSE]))
  n_combos <- nrow(unique(frame[,
    unique(c(unit_vars, psu_vars)),
    drop = FALSE
  ]))
  if (n_combos == n_units) {
    return(invisible(NULL))
  }
  advice <- c(units1, if (!is.na(hit)) unname(carried_hit))
  abort_samplyr(
    c(
      "A unit of {stage_token(design, stage_idx)} spans more than one
       primary unit of the previous phase.",
      "x" = "{.field {unit_vars}} holds rows of several of the previous
             phase's {.field {psu_vars}} units, while a phase subsamples the
             primary units the previous phase selected.",
      "i" = "Stratify by {.field {advice}} to draw within each of them."
    ),
    class = "samplyr_error_phase_cluster_spans_psu",
    call = call
  )
}

#' Link a stage's frame to the units its parent stage selected
#'
#' Replaces the earlier `subset_frame_to_sample()`, which intersected the
#' required ancestry with whatever columns the two tables shared and could
#' reach a join with an empty key.
#'
#' @return The frame restricted to selected parents, plus the resolved
#'   ancestry.
#' @noRd
link_stage_frame <- function(
  frame,
  previous_sample,
  design,
  stage_idx,
  frame_index = 1L,
  frame_label = NULL,
  phase_link_vars = character(0),
  unit_vars = character(0),
  check_coverage = TRUE,
  parent_drawn = TRUE,
  call = caller_env()
) {
  parent_vars <- collect_ancestor_cluster_vars(design, stage_idx)
  # Rows of the previous phase's sample carry their own phase keys, with the
  # row positions that link the phases, so nothing is carried by parent.
  if (any(grepl("^\\.phase[0-9]+_row$", names(frame)))) {
    phase_link_vars <- character(0)
  }

  if (length(parent_vars) == 0) {
    abort_samplyr(
      c(
        "{stage_token(design, stage_idx)} has no parent identifier to link to.",
        "x" = "No earlier stage declared its sampling units with
               {.fn cluster_by}.",
        "i" = "Multi-stage designs link through the units an earlier stage
               selected."
      ),
      class = "samplyr_error_frame_missing_ancestry",
      call = call
    )
  }

  check_parent_vars_present(
    frame,
    previous_sample,
    parent_vars,
    design,
    stage_idx,
    frame_index,
    frame_label,
    call = call
  )
  check_parent_key_types(
    frame,
    previous_sample,
    parent_vars,
    design,
    stage_idx,
    frame_index,
    frame_label,
    call = call
  )
  empty_parents <- if (check_coverage) {
    check_realized_parent_coverage(
      frame,
      previous_sample,
      parent_vars,
      design,
      stage_idx,
      frame_index,
      frame_label,
      drawn = parent_drawn,
      call = call
    )
  }

  # A frame linked to its own rows keeps them all, so skip the slice that
  # would copy it.
  same_rows <- rlang::is_reference(frame, previous_sample) &&
    slice_keeps_frame(frame)
  parent_row <- NULL
  linked <- if (same_rows) {
    sliced_row_names(frame)
  } else {
    parent_row <- match_complete_parents(frame, previous_sample, parent_vars)
    rows <- which(!is.na(parent_row))
    parent_row <- parent_row[rows]
    vctrs::vec_slice(frame, rows)
  }

  # Design variables of completed stages of this design.
  linked <- carry_vars_by_parent(
    linked,
    previous_sample,
    prior_design_carry_vars(design, stage_idx),
    design,
    stage_idx,
    parent_vars,
    frame_index,
    frame_label,
    same_rows = same_rows,
    parent_row = parent_row,
    call = call
  )

  linked <- carry_vars_by_parent(
    linked,
    previous_sample,
    prior_stage_mos_vars(design, stage_idx),
    design,
    stage_idx,
    parent_vars,
    frame_index,
    frame_label,
    keep_present = TRUE,
    same_rows = same_rows,
    parent_row = parent_row,
    call = call
  )

  # Other columns of the selected units, where this frame has none of its own.
  linked <- carry_vars_by_parent(
    linked,
    previous_sample,
    unit_vars,
    design,
    stage_idx,
    parent_vars,
    frame_index,
    frame_label,
    keep_present = TRUE,
    same_rows = same_rows,
    parent_row = parent_row,
    call = call
  )

  # Preserve prior-phase identifiers across normalized registers.
  linked <- carry_vars_by_parent(
    linked,
    previous_sample,
    phase_link_vars,
    design,
    stage_idx,
    parent_vars,
    frame_index,
    frame_label,
    same_rows = same_rows,
    parent_row = parent_row,
    call = call
  )

  # The selected rows of the empty parents, which an export stands in for.
  empty_rows <- if (!is_null(empty_parents) && nrow(empty_parents) > 0L) {
    at <- vctrs::vec_in(
      previous_sample[parent_vars],
      empty_parents[parent_vars]
    )
    as.data.frame(vctrs::vec_slice(previous_sample, at))
  }

  list(
    frame = linked,
    parent_vars = parent_vars,
    empty_parents = empty_parents,
    empty_rows = empty_rows
  )
}

## Permanent random numbers across the stages of a design

#' One stage's entry in the record of the PRNs a design drew on
#'
#' A stage drawn on PRNs with a stage below it has an entry: the key of its
#' units, its PRN column, and the value each unit was selected on. The key
#' holds the hit of each stage drawn with replacement where the rows carry
#' it, since each hit of a unit is listed and drawn on its own. An executed
#' stage leaves out the units it took with certainty, which were taken
#' whatever their PRN. A stage not yet drawn keeps every candidate unit, and
#' its frame, from which `prn_walk_chances()` reads its certainty units when
#' a later stage shares a value.
#'
#' The last stage of a design has an entry once executed, for a later phase
#' drawn from the sample. It is keyed by `.sample_id`, holds every row, and
#' gives `NA` to the rows taken with certainty.
#' @noRd
prn_record_entry <- function(
  design,
  stage_idx,
  rows,
  executed = FALSE,
  hits_listed = NULL
) {
  prn <- design$stages[[stage_idx]]$draw_spec$prn
  if (is_null(prn) || !is.numeric(rows[[prn]])) {
    return(NULL)
  }
  entry <- prn_record_rows(design, stage_idx, rows, executed, prn)
  if (!is_null(entry)) {
    entry$hits_listed <- hits_listed
  }
  entry
}

#' @noRd
prn_record_rows <- function(design, stage_idx, rows, executed, prn) {
  if (stage_idx >= length(design$stages)) {
    if (!executed || !".sample_id" %in% names(rows)) {
      return(NULL)
    }
    value <- rows[[prn]]
    value[executed_certainty(design, stage_idx, rows)] <- NA_real_
    return(list(
      stage = stage_idx,
      prn = prn,
      key = ".sample_id",
      value = ".prn",
      table = vctrs::new_data_frame(
        list(.sample_id = rows$.sample_id, .prn = value)
      ),
      frame = NULL
    ))
  }
  key <- collect_ancestor_cluster_vars(design, stage_idx + 1L)
  if (length(key) == 0L || !all(key %in% names(rows))) {
    return(NULL)
  }
  for (k in seq_len(stage_idx)) {
    hit <- stage_column("draw", k)
    if (hit %in% names(rows)) {
      strata <- intersect(design$stages[[k]]$strata$vars, names(rows))
      key <- unique(c(key, strata, hit))
    }
  }
  frame <- if (!executed) rows
  if (executed) {
    rows <- vctrs::vec_slice(rows, !executed_certainty(design, stage_idx, rows))
  }
  # The values go in a column no key column is named after.
  value <- ".prn"
  while (value %in% key) {
    value <- paste0(".", value)
  }
  table <- vctrs::new_data_frame(
    c(.subset(rows, key), stats::setNames(list(rows[[prn]]), value)),
    n = nrow(rows)
  )
  table <- vctrs::vec_slice(table, vctrs::vec_unique_loc(table[key]))
  list(
    stage = stage_idx,
    prn = prn,
    key = key,
    value = value,
    table = table,
    frame = frame
  )
}

#' Which rows of an executed stage it took with certainty
#'
#' An inclusion probability of one is certainty. An expected hit count of
#' one is not, so under replacement only the units a certainty rule took
#' count, as `.certainty_k` marks them.
#' @noRd
executed_certainty <- function(design, stage_idx, rows) {
  flags <- rows[[stage_column("certainty", stage_idx)]]
  if (!is_null(flags)) {
    return(flags %in% TRUE)
  }
  weight <- rows[[stage_column("weight", stage_idx)]]
  if (
    is_null(weight) ||
      is_multi_hit_method(design$stages[[stage_idx]]$draw_spec)
  ) {
    return(rep.int(FALSE, nrow(rows)))
  }
  is_certainty_probability(1 / weight)
}

## PRNs under a parent that can select a unit more than once

#' The stages among `stages` drawn by a multi-hit method
#' @noRd
multi_hit_stages <- function(design, stages) {
  stages[vapply(
    design$stages[stages],
    function(s) is_multi_hit_method(s$draw_spec),
    logical(1)
  )]
}

#' Can a stage select one unit more than once?
#'
#' Only a multi-hit method can, and only in a pool whose take beyond its
#' certainty units is two draws or more. A minimum-replacement stage gives a
#' unit the whole part of its expected hits or one more, so it also needs a
#' unit expected more than once. `record` is the stage's frame digest,
#' recorded at execution or resolved ex ante. Without it the design decides
#' where it can, and `NA` leaves the answer to the frame.
#' @noRd
stage_can_repeat <- function(design, stage_idx, record = NULL) {
  draw <- design$stages[[stage_idx]]$draw_spec
  if (!is_multi_hit_method(draw) || design_draws_once(draw)) {
    return(FALSE)
  }
  pools <- record$pools
  if (is_null(pools) || nrow(pools) == 0L) {
    return(if (design_draws_twice(design$stages[[stage_idx]])) TRUE else NA)
  }
  units <- record$units
  certain <- 0
  if ("is_certainty" %in% names(units)) {
    flag <- units$is_certainty %in% TRUE
    certain <- tabulate(match(units$pool_id[flag], pools$pool_id), nrow(pools))
  }
  if (isTRUE(all(pools$n_target - certain <= 1))) {
    return(FALSE)
  }
  if (draw$method %in% pmr_methods) {
    top <- digest_top_hits(record)
    if (!is.na(top) && top <= 1 + sqrt(.Machine$double.eps)) {
      return(FALSE)
    }
  }
  TRUE
}

#' Does the design give each pool of a stage one draw at most?
#' @noRd
design_draws_once <- function(draw) {
  n <- draw$n
  if (is.data.frame(n)) {
    n <- n[["n"]]
  }
  is.numeric(n) &&
    length(n) > 0L &&
    !anyNA(n) &&
    all(n <= 1) &&
    is_null(draw$min_n)
}

#' Does the design alone give some pool two independent draws?
#'
#' A built-in with-replacement method with one size `n` of two or more per
#' stratum and no rule that takes units out of the draw.
#' @noRd
design_draws_twice <- function(stage) {
  draw <- stage$draw_spec
  n <- draw$n
  is_null(draw$method_type) &&
    draw$method %in% wr_methods &&
    is.numeric(n) &&
    !is.data.frame(n) &&
    length(n) == 1L &&
    isTRUE(n >= 2) &&
    is_null(stage$strata$alloc) &&
    is_null(draw$max_n) &&
    is_null(draw$certainty_size) &&
    is_null(draw$certainty_prop)
}

#' The largest expected hits of a unit outside certainty in a digest stage
#'
#' `NA` when the digest summarized the chances into bins of several units.
#' @noRd
digest_top_hits <- function(record) {
  units <- record$units
  if ("chance" %in% names(units)) {
    free <- !(units$is_certainty %in% TRUE)
    return(if (any(free)) max(units$chance[free]) else 0)
  }
  if ("chance" %in% names(record$pools)) {
    return(max(record$pools$chance))
  }
  bins <- record$chance_distribution
  if (is.data.frame(bins) && all(bins$n_units <= 1L)) {
    return(max(c(bins$chance, 0)))
  }
  NA_real_
}

#' Does a stage take every unit of every pool?
#'
#' Its subsamples are then the same under any draw, so PRNs shared across
#' the hits of a parent change nothing.
#' @noRd
stage_takes_all_units <- function(design, stage_idx, record = NULL) {
  draw <- design$stages[[stage_idx]]$draw_spec
  frac <- draw$frac
  if (is.data.frame(frac)) {
    frac <- frac$frac
  }
  bernoulli_all <- identical(draw$method, "bernoulli") &&
    is.numeric(frac) &&
    length(frac) > 0L &&
    all(frac == 1)
  if (design_takes_every_unit(draw) || bernoulli_all) {
    return(TRUE)
  }
  pools <- record$pools
  !is_null(pools) &&
    nrow(pools) > 0L &&
    !is_multi_hit_method(draw) &&
    isTRUE(all(abs(pools$n_expected - pools$N) <= 1e-9 * pmax(pools$N, 1)))
}

#' Do two hits of one unit share a PRN value?
#'
#' PRNs are continuous uniforms, so a tie is a copy. `unit` names the
#' columns that identify the repeated unit and `hit` the column of its hit.
#' @noRd
prn_copied_across_hits <- function(rows, prn, unit, hit) {
  value <- rows[[prn]]
  keep <- !is.na(value)
  cells <- vctrs::new_data_frame(
    stats::setNames(
      c(unname(.subset(rows, unit)), list(value)),
      paste0("v", seq_len(length(unit) + 1L))
    ),
    n = length(value)
  )
  pairs <- vctrs::vec_unique(vctrs::new_data_frame(list(
    cell = vctrs::vec_group_id(cells)[keep],
    hit = rows[[hit]][keep]
  )))
  anyDuplicated(pairs$cell) > 0L
}

#' The columns of `rows` that identify a unit of stage `j`
#' @noRd
hit_unit_vars <- function(design, j, rows) {
  intersect(
    c(
      collect_ancestor_strata_vars(design, j + 1L),
      collect_ancestor_cluster_vars(design, j + 1L),
      draw_columns(seq_len(j - 1L))
    ),
    names(rows)
  )
}

#' Which repeated parents does a stage's frame list hit by hit?
#'
#' One flag per stage above drawn by a multi-hit method, named by its
#' number. The frame lists the hits of stage `j` apart when it carries
#' `.draw_j` and no two hits of a unit share a PRN. A stage drawn from an
#' earlier phase's sample gets the flag `phase`: at the first stage, whose
#' rows are that sample's rows, the same test runs on them for every
#' multi-hit stage of the earlier phase; a later stage lists no hit apart.
#' `NULL` for a stage drawn on no PRNs.
#' @noRd
stage_frame_lists_hits <- function(
  design,
  stage_idx,
  frame,
  prev_sample = NULL
) {
  prn <- design$stages[[stage_idx]]$draw_spec$prn
  if (is_null(prn)) {
    return(NULL)
  }
  lists_apart <- function(design, j, rows) {
    hit <- stage_column("draw", j)
    all(c(hit, prn) %in% names(rows)) &&
      !prn_copied_across_hits(rows, prn, hit_unit_vars(design, j, rows), hit)
  }
  above <- multi_hit_stages(design, seq_len(stage_idx - 1L))
  flags <- vapply(above, lists_apart, logical(1), design = design, rows = frame)
  names(flags) <- as.character(above)
  if (is_tbl_sample(prev_sample)) {
    design1 <- get_design(prev_sample)
    rows <- as.data.frame(prev_sample)
    earlier <- multi_hit_stages(design1, get_stages_executed(prev_sample))
    flags[["phase"]] <- stage_idx == 1L &&
      all(vapply(
        earlier,
        lists_apart,
        logical(1),
        design = design1,
        rows = rows
      ))
  }
  flags
}

#' The per-hit listing flags of an executed sample's PRN record, by stage
#' @noRd
sample_prn_hits_listed <- function(sample) {
  record <- sample_prn_record(sample)
  flags <- lapply(record, function(e) e$hits_listed)
  stats::setNames(flags, vapply(record, function(e) as.character(e$stage), ""))
}

#' The first stage drawn on PRNs below a parent that can repeat a unit
#'
#' Each hit of a parent draws its own subsample. On the same PRNs those
#' subsamples are copies of one another, while every variance route reads
#' the hits as independent. `record(k)` gives stage `k`'s digest or `NULL`,
#' `listed` the flags of `stage_frame_lists_hits()` by stage, and `earlier`
#' the first repeating stage of an earlier phase, a parent of every stage of
#' this one. A stage is exempt when it takes every unit, or when its frame
#' listed the hits of each repeating parent apart. `repeats` is `TRUE` for
#' a refusal and `NA` when only the frame can tell.
#' @noRd
prn_repeated_stage_problem <- function(
  design,
  stages,
  record = function(k) NULL,
  listed = list(),
  earlier = NULL
) {
  for (k in stages) {
    if (
      is_null(design$stages[[k]]$draw_spec$prn) ||
        stage_takes_all_units(design, k, record(k))
    ) {
      next
    }
    flags <- listed[[as.character(k)]]
    for (j in multi_hit_stages(design, seq_len(k - 1L))) {
      repeats <- stage_can_repeat(design, j, record(j))
      if (!isFALSE(repeats) && !isTRUE(flags[as.character(j)][[1]])) {
        return(list(
          design = design,
          stage = k,
          parent_design = design,
          parent = j,
          parent_phase = NULL,
          repeats = repeats,
          decided_by = if (isTRUE(stage_can_repeat(design, j))) {
            "design"
          } else {
            "frame"
          }
        ))
      }
    }
    if (!is_null(earlier) && !isTRUE(flags["phase"][[1]])) {
      return(list(
        design = design,
        stage = k,
        parent_design = earlier$design,
        parent = earlier$stage,
        parent_phase = earlier$phase,
        repeats = TRUE,
        decided_by = "sample"
      ))
    }
  }
  NULL
}

#' The first stage of a sample that can repeat a unit, from its digest
#' @noRd
sample_repeating_stage <- function(sample) {
  design <- get_design(sample)
  record <- sample_digest_record(sample)
  for (j in multi_hit_stages(design, get_stages_executed(sample))) {
    if (!isFALSE(stage_can_repeat(design, j, record(j)))) {
      return(j)
    }
  }
  NULL
}

#' A lookup of a sample's recorded digest by stage
#' @noRd
sample_digest_record <- function(sample) {
  stages <- attr(sample, "metadata")$frame_digest$stages
  ids <- vapply(stages, function(s) as.integer(s$stage_id %||% NA), 1L)
  function(k) {
    pos <- match(k, ids)
    if (is.na(pos)) NULL else stages[[pos]]
  }
}

#' The phases of a sample, the first one first
#' @noRd
sample_phase_chain <- function(x) {
  chain <- list()
  while (is_tbl_sample(x)) {
    chain <- c(list(x), chain)
    x <- get_prev_phase(x)$sample
  }
  chain
}

#' The first PRN stage of any phase of `x` drawn under a repeating parent
#'
#' Phases are read from the first, so a problem of phase 1 is named on a
#' phase-2 sample too. A later phase draws from the rows of every earlier
#' one, so their stages that can repeat a unit are parents of each of its
#' stages.
#' @noRd
prn_repeated_parent_problem <- function(x) {
  chain <- sample_phase_chain(x)
  earlier <- NULL
  for (p in seq_along(chain)) {
    s <- chain[[p]]
    found <- prn_repeated_stage_problem(
      get_design(s),
      get_stages_executed(s),
      sample_digest_record(s),
      sample_prn_hits_listed(s),
      earlier
    )
    if (!is_null(found)) {
      # Every export refuses what the sample cannot clear.
      found$repeats <- TRUE
      if (!identical(found$decided_by, "design")) {
        found$decided_by <- "sample"
      }
      found$phase <- if (length(chain) > 1L) p
      return(found)
    }
    j <- sample_repeating_stage(s)
    if (is_null(earlier) && !is_null(j)) {
      earlier <- list(design = get_design(s), stage = j, phase = p)
    }
  }
  NULL
}

#' Name a stage, with its phase when the sample has several
#' @noRd
prn_stage_where <- function(design, stage, phase) {
  where <- stage_token(design, stage)
  if (is_null(phase)) where else paste0(where, " of phase ", phase)
}

#' The explanation shared by the refusal, the message and the report
#' @noRd
prn_repeated_parent_lines <- function(found) {
  parent_phase <- found$parent_phase %||% found$phase
  list(
    stage = prn_stage_where(found$design, found$stage, found$phase),
    parent = prn_stage_where(found$parent_design, found$parent, parent_phase),
    prn = found$design$stages[[found$stage]]$draw_spec$prn,
    listing = if (is_null(found$parent_phase)) {
      stage_column("draw", found$parent)
    }
  )
}

#' Refuse a variance or joint computation over PRNs reused across hits
#' @noRd
check_prn_repeated_parent <- function(x, fn_name, call = caller_env()) {
  if (!is_tbl_sample(x)) {
    return(invisible(NULL))
  }
  found <- prn_repeated_parent_problem(x)
  if (is_null(found)) {
    return(invisible(NULL))
  }
  at <- prn_repeated_parent_lines(found)
  remedy <- if (is_null(at$listing)) {
    "The weights hold. For a variance, draw that stage without {.arg prn},
     or give each hit of the earlier phase permanent random numbers of its
     own."
  } else {
    "The weights hold. For a variance, draw that stage without {.arg prn},
     or list each hit with rows and permanent random numbers of its own (a
     frame that carries {.field {at$listing}})."
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot treat the hits of a repeated unit as
       independent at {at$stage}.",
      "x" = "{at$stage} selects on the permanent random numbers
             {.field {at$prn}}, and {at$parent} can select a unit more than
             once. Every hit of that unit draws on the same numbers, so its
             subsamples are copies, and the variance would read them as
             independent draws.",
      "i" = remedy
    ),
    class = "samplyr_error_prn_repeated_parent",
    call = call
  )
}

#' Say once at execution that the hits of a repeated unit share PRNs
#'
#' Only for a stage of the phase just drawn, since an earlier phase said it
#' when it was drawn.
#' @noRd
inform_prn_repeated_parent <- function(sample) {
  found <- prn_repeated_parent_problem(sample)
  if (
    is_null(found) ||
      (!is_null(found$phase) && found$phase < sample_phase_number(sample))
  ) {
    return(invisible(NULL))
  }
  at <- prn_repeated_parent_lines(found)
  inform_samplyr(
    c(
      "{at$stage} draws every hit of a repeated unit on the same permanent
       random numbers.",
      "i" = "The weights hold, but the hits are dependent, and the variance
             exports and {.fn joint_expectation} refuse the sample.",
      "i" = if (!is_null(at$listing)) {
        "A frame that carries {.field {at$listing}} and permanent random
         numbers of each hit's own lists the hits apart."
      }
    ),
    class = "samplyr_message_prn_repeated_parent",
    stage = found$stage,
    operation = "prn_repeated_parent"
  )
  invisible(NULL)
}

#' @noRd
add_prn_record <- function(record, entry) {
  if (is_null(entry)) record else c(record, list(entry))
}

#' The PRN record an executed sample carries, or `NULL`
#' @noRd
sample_prn_record <- function(sample) {
  if (is_tbl_sample(sample)) attr(sample, "metadata")$prn_record
}

#' The PRN record of a sample whose next stages draw on PRNs
#'
#' Every executed PRN stage with a stage below leaves an entry. A sample
#' without one, made by an earlier version or stripped of its metadata,
#' cannot show which values a later stage's PRNs must differ from, so a
#' stage drawing on PRNs is refused rather than checked against nothing.
#' @noRd
continued_prn_record <- function(sample, design, stages, call = caller_env()) {
  record <- sample_prn_record(sample)
  has_prn <- function(k) !is_null(design$stages[[k]]$draw_spec$prn)
  if (
    !is_tbl_sample(sample) ||
      !any(vapply(stages, has_prn, logical(1)))
  ) {
    return(record)
  }
  above <- Filter(
    function(k) has_prn(k) && k < length(design$stages),
    get_stages_executed(sample)
  )
  recorded <- vapply(record, function(entry) entry$stage, numeric(1))
  missing <- setdiff(above, recorded)
  if (length(missing) == 0L) {
    return(record)
  }
  first <- Find(has_prn, stages)
  abort_samplyr(
    c(
      "{stage_token(design, first)} cannot be checked against the permanent
       random numbers {stage_token(design, missing[[1]])} drew on.",
      "x" = "The sample carries no record of them.",
      "i" = "It was made by an earlier version of samplyr, or lost its
             metadata. Execute the design again from its frames."
    ),
    class = "samplyr_error_prn_record_missing",
    call = call
  )
}

#' The PRNs the phases a sample was drawn from selected its rows on
#'
#' A later phase draws from the rows of the sample, which it numbers by
#' position, so each entry is keyed by that position. The entries cover the
#' sample's own stages and those of every phase before it. Rows taken with
#' certainty are left out, as in the record.
#' @noRd
phase_prn_record <- function(source, design, stages, call = caller_env()) {
  has_prn <- function(k) !is_null(design$stages[[k]]$draw_spec$prn)
  if (!is_tbl_sample(source) || !any(vapply(stages, has_prn, logical(1)))) {
    return(NULL)
  }
  first <- stage_token(design, Find(has_prn, stages))
  position <- phase_row_column(source)
  lapply(phase_prn_values(source, first, call = call), function(entry) {
    table <- if (entry$by_row) {
      kept <- which(!is.na(entry$value))
      stats::setNames(list(kept, entry$value[kept]), c(position, ".prn"))
    } else {
      list(.prn = unique(entry$value))
    }
    list(
      stage = 0L,
      label = entry$label,
      prn = entry$prn,
      key = if (entry$by_row) position else character(0),
      value = ".prn",
      table = vctrs::new_data_frame(table),
      frame = NULL,
      source = if (entry$by_row) {
        list(rows = as.data.frame(source), value = entry$value)
      }
    )
  })
}

#' A phase entry keyed by the cluster ids a listing shares with the phase
#'
#' A register listed apart from the phase's sample carries no row number of
#' it, but the ids of the clusters its rows belong to. The values of the
#' phase rows of each cluster then stand for the rows listed under it.
#' Returns `NULL` when the two share no cluster id.
#' @noRd
phase_entry_by_cluster <- function(entry, frame, design, stage_idx) {
  rows <- entry$source$rows
  key <- Reduce(
    intersect,
    list(
      collect_ancestor_cluster_vars(design, stage_idx),
      names(rows),
      names(frame)
    )
  )
  # Keys of compatible types match, as check_parent_key_types() links them.
  comparable <- vapply(
    key,
    function(v) {
      tryCatch(
        {
          vctrs::vec_ptype2(rows[[v]], frame[[v]])
          TRUE
        },
        error = function(e) FALSE
      )
    },
    logical(1)
  )
  if (length(key) == 0L || !all(comparable)) {
    return(NULL)
  }
  kept <- which(!is.na(entry$source$value))
  table <- vctrs::new_data_frame(
    c(.subset(rows, key), list(.prn = entry$source$value)),
    n = nrow(rows)
  )
  entry$key <- key
  entry$table <- vctrs::vec_unique(vctrs::vec_slice(table, kept))
  entry
}

#' The PRN values behind each row of a sample, phase by phase
#'
#' One entry per executed PRN stage of the sample and of the phases before
#' it. `value` follows the rows of the sample when `by_row` is true. A phase
#' whose rows the sample no longer numbers gives its values without rows,
#' and any of them then counts for every row. A stage that left no record
#' of its values is refused.
#' @noRd
phase_prn_values <- function(sample, first, depth = 0L, call = caller_env()) {
  phase <- get_design(sample)
  rows <- as.data.frame(sample)
  record <- sample_prn_record(sample)
  where <- if (depth == 0L) {
    "the previous phase"
  } else {
    paste("phase", sample_phase_index(sample))
  }
  out <- list()
  for (k in get_stages_executed(sample)) {
    prn <- phase$stages[[k]]$draw_spec$prn
    if (is_null(prn)) {
      next
    }
    label <- paste(stage_token(phase, k), "of", where)
    entry <- Find(function(e) isTRUE(e$stage == k), record)
    at <- if (!is_null(entry) && all(entry$key %in% names(rows))) {
      vctrs::vec_match(rows[entry$key], entry$table[entry$key])
    }
    if (is_null(at) || (identical(entry$key, ".sample_id") && anyNA(at))) {
      abort_samplyr(
        c(
          "{first} cannot be checked against the permanent random numbers
           {label} drew on.",
          "x" = "The sample it draws from carries no record of them.",
          "i" = "It was made by an earlier version of samplyr, or lost its
                 metadata. Execute its design again from its frames."
        ),
        class = "samplyr_error_prn_record_missing",
        call = call
      )
    }
    out <- c(
      out,
      list(list(
        label = label,
        prn = prn,
        by_row = TRUE,
        value = entry$table[[entry$value]][at]
      ))
    )
  }
  older <- sample_prev_phase(sample)$sample
  if (!is_tbl_sample(older)) {
    return(out)
  }
  at <- rows[[phase_row_column(older)]]
  inherited <- lapply(
    phase_prn_values(older, first, depth + 1L, call = call),
    function(entry) {
      if (entry$by_row && !is_null(at)) {
        entry$value <- entry$value[at]
      } else {
        entry$by_row <- FALSE
        entry$value <- entry$value[!is.na(entry$value)]
      }
      entry
    }
  )
  c(out, inherited)
}

#' Refuse a stage that draws on the PRNs a stage above drew on
#'
#' The chance of a unit is the product of its stage chances, which holds only
#' when each stage draws independently of the stages above it. A row of this
#' stage whose PRN equals the value its unit at a stage above was selected
#' on repeats that draw, whatever the two columns are called. PRNs are
#' continuous uniforms, so a tie is a copy. Matching goes through the record
#' of the values each stage drew on, never through a column of the same name
#' in the frame above, which may hold other values. A unit taken with
#' certainty draws nothing on its PRN, so a tie is exempt where either stage
#' takes its unit for certain, as in a census. So is a tie on a row no
#' selection can reach, which `unreachable()` names when called.
#' @noRd
check_stage_prn_record <- function(
  frame,
  record,
  design,
  stage_idx,
  unreachable = NULL,
  call = caller_env()
) {
  prn <- design$stages[[stage_idx]]$draw_spec$prn
  if (
    is_null(prn) ||
      length(record) == 0L ||
      !is.numeric(frame[[prn]]) ||
      nrow(frame) == 0L
  ) {
    return(invisible(NULL))
  }
  own <- NULL
  for (entry in record) {
    # A listing without a phase's row number is matched through its clusters.
    if (!is_null(entry$source) && !all(entry$key %in% names(frame))) {
      entry <- phase_entry_by_cluster(entry, frame, design, stage_idx) %||%
        entry
    }
    # A listing without a hit's number is drawn under every hit of its unit,
    # and one sharing no key with a phase under every row of that phase.
    key <- intersect(entry$key, names(frame))
    clusters <- if (is_null(entry$label)) {
      collect_ancestor_cluster_vars(design, entry$stage + 1L)
    }
    if (
      entry$stage >= stage_idx ||
        nrow(entry$table) == 0L ||
        !all(clusters %in% key)
    ) {
      next
    }
    rows <- vctrs::new_data_frame(
      c(.subset(frame, key), stats::setNames(list(frame[[prn]]), entry$value)),
      n = nrow(frame)
    )
    tied <- which(vctrs::vec_in(rows, entry$table[c(key, entry$value)]))
    if (length(tied) > 0L && !is_null(entry$frame)) {
      certain <- prn_walk_chances(design, entry$stage, entry$frame)$certain
      listed <- vctrs::new_data_frame(.subset(entry$frame, key))
      tied <- tied[
        !vctrs::vec_in(
          vctrs::vec_slice(rows[key], tied),
          vctrs::vec_slice(listed, certain)
        )
      ]
    }
    if (length(tied) > 0L) {
      own <- own %||% prn_walk_chances(design, stage_idx, frame)$certain
      tied <- tied[!own[tied]]
    }
    if (length(tied) > 0L && !is_null(unreachable)) {
      tied <- tied[!unreachable()[tied]]
    }
    if (length(tied) == 0L) {
      next
    }
    above <- entry$label %||% stage_token(design, entry$stage)
    abort_samplyr(
      c(
        "{stage_token(design, stage_idx)} selects on the permanent random
         numbers {above} drew on.",
        "x" = "{.field {prn}} holds, on {length(tied)} row{?s}, the value of
               {.field {entry$prn}} the row's unit was selected on at
               {above}.",
        "i" = "The two selections are then dependent, so their chances do
               not multiply and the weights would be wrong.",
        "i" = "Permanent random numbers are continuous uniforms, so a tie is
               a copy. Give each stage its own, drawn independently of those
               of the stages above it."
      ),
      class = "samplyr_error_prn_shared",
      call = call
    )
  }
  invisible(NULL)
}

#' Which rows of a stage not yet drawn it takes for certain, or cannot take
#'
#' The chances are those `exante_expectation()` resolves, pool by pool. An
#' inclusion probability of one is certainty, and under replacement only the
#' units a certainty rule takes. A chance of zero cannot be selected. A
#' stage whose chances cannot be resolved without drawing names no row
#' either way.
#' @return A list of two logical vectors over the rows, `certain` and
#'   `excluded`.
#' @noRd
prn_walk_chances <- function(design, stage_idx, frame) {
  n_rows <- nrow(frame)
  if (prn_stage_takes_all(design$stages[[stage_idx]]$draw_spec)) {
    return(list(
      certain = rep.int(TRUE, n_rows),
      excluded = rep.int(FALSE, n_rows)
    ))
  }
  resolved <- tryCatch(
    {
      registry <- if (stage_idx > 1L) {
        ancestors <- collect_ancestor_cluster_vars(design, stage_idx)
        keys <- unique(digest_path_keys(frame, seq_len(n_rows), ancestors))
        stats::setNames(seq_along(keys), keys)
      }
      suppressWarnings(suppressMessages(
        resolve_exante_pools(design, stage_idx, frame, registry)
      ))
    },
    error = function(e) NULL
  )
  certain <- rep.int(FALSE, n_rows)
  excluded <- rep.int(FALSE, n_rows)
  for (pool in resolved$pools) {
    flags <- if (resolved$wr) {
      seq_along(pool$chance) %in% pool$certain
    } else {
      is_certainty_probability(pool$chance)
    }
    certain[pool$rows] <- flags[pool$row_units]
    excluded[pool$rows] <- (pool$chance <= 0)[pool$row_units]
  }
  list(certain = certain, excluded = excluded)
}

#' Which rows of each walked frame no selection can reach
#'
#' A row is out of reach when its own stage gives it a chance of zero, or
#' when the row of the stage above it is out of reach. Returns a function of
#' the walk position, which resolves the stages only when asked, since the
#' guard asks only on a tie.
#' @noRd
prn_walk_unreachable <- function(design) {
  frames <- list()
  stages <- integer(0)
  resolved <- list()
  list(
    add = function(stage_idx, frame) {
      frames[[length(frames) + 1L]] <<- frame
      stages[[length(frames)]] <<- stage_idx
    },
    at = function(i) {
      while (length(resolved) < i) {
        j <- length(resolved) + 1L
        out <- prn_walk_chances(design, stages[[j]], frames[[j]])$excluded
        if (j > 1L) {
          above <- frames[[j - 1L]]
          key <- intersect(
            collect_ancestor_cluster_vars(design, stages[[j]]),
            intersect(names(frames[[j]]), names(above))
          )
          if (length(key) > 0L) {
            out <- out |
              vctrs::vec_in(
                vctrs::new_data_frame(.subset(frames[[j]], key)),
                vctrs::vec_slice(
                  vctrs::new_data_frame(.subset(above, key)),
                  resolved[[j - 1L]]
                )
              )
          }
        }
        resolved[[j]] <<- out
      }
      resolved[[i]]
    }
  )
}

#' Whether a stage drawn on PRNs selects every unit whatever their values
#'
#' A rate of one takes every unit by Bernoulli sampling, and by any method
#' of fixed size without replacement.
#' @noRd
prn_stage_takes_all <- function(draw) {
  frac <- draw$frac
  if (is.data.frame(frac)) {
    frac <- frac$frac
  }
  is.numeric(frac) &&
    length(frac) > 0L &&
    all(frac == 1) &&
    is_null(draw$max_n) &&
    (identical(draw$method, "bernoulli") ||
      (is_wor_method(draw) && !is_random_size_method(draw)))
}

#' Whether slicing every row gives back the frame
#'
#' True for columns `vctrs::vec_slice()` returns unchanged when it takes
#' every row: atomic vectors, factors, dates and date-times. Anything else
#' goes through the slice.
#' @noRd
slice_keeps_frame <- function(frame) {
  all(vapply(
    frame,
    function(col) {
      is.atomic(col) &&
        !is.array(col) &&
        (!is.object(col) || inherits(col, c("factor", "Date", "POSIXct")))
    },
    logical(1)
  ))
}

#' A frame with the row names `vctrs::vec_slice()` would give it
#'
#' A slice keeps character row names and replaces integer ones with the
#' automatic form.
#' @noRd
sliced_row_names <- function(frame) {
  rn <- attr(frame, "row.names")
  if (is.integer(rn)) {
    attr(frame, "row.names") <- .set_row_names(length(rn))
  }
  frame
}

#' Selected units a later stage found empty, per stage and replicate
#'
#' Kept in the sample's metadata rather than its digest, which
#' `frame_digest = "none"` omits, because export has to say when a stage
#' ran with empty parents. `rows` holds their rows in the sample of the
#' stage above, one per draw, which an export turns into zero rows.
#' @noRd
add_empty_parents <- function(
  records,
  stage,
  keys,
  rows = NULL,
  replicate = NA_integer_
) {
  if (is_null(keys) || nrow(keys) == 0L) {
    return(records)
  }
  c(
    records,
    list(list(
      stage = as.integer(stage),
      replicate = as.integer(replicate),
      n = nrow(keys),
      keys = as.data.frame(keys),
      rows = rows
    ))
  )
}

#' The pools of a random-size stage in which the draw selected nothing
#'
#' A fixed-size stage takes at least one unit in every pool, since execution
#' refuses a take of zero, but a random-size draw can take none from a pool
#' that has units. That pool then leaves no row, and when it is the only
#' pool of its parent, the parent leaves none either. A pool is a stratum of
#' the stage within one parent (its ancestry and hit), read off the stage's
#' linked frame, and `N` counts its units: rows, or clusters at a clustered
#' stage. Whatever the frame digest, this is kept.
#' @return `NULL` when the stage is of fixed size or no pool is empty, else
#'   a list of `keys` (one row per empty pool), `N` and `parent_vars`.
#' @noRd
stage_empty_pools <- function(
  frame,
  result,
  draw_spec,
  split_vars,
  strata_vars,
  cluster_vars
) {
  if (!is_random_size_method(draw_spec) || nrow(frame) == 0L) {
    return(NULL)
  }
  key_vars <- unique(c(split_vars, strata_vars))
  pools <- if (length(key_vars) == 0L) {
    vctrs::new_data_frame(list(), n = 1L)
  } else {
    vctrs::vec_unique(frame[key_vars])
  }
  empty <- if (nrow(result) == 0L) {
    rep(TRUE, nrow(pools))
  } else if (length(key_vars) == 0L) {
    FALSE
  } else {
    !vctrs::vec_in(pools, result[key_vars])
  }
  if (!any(empty)) {
    return(NULL)
  }
  units <- if (length(cluster_vars) > 0L) {
    vctrs::vec_unique(frame[unique(c(key_vars, cluster_vars))])
  } else {
    frame
  }
  pool_of <- if (length(key_vars) == 0L) {
    rep(1L, nrow(units))
  } else {
    vctrs::vec_match(units[key_vars], pools)
  }
  N <- tabulate(pool_of, nbins = nrow(pools))
  list(
    keys = as.data.frame(vctrs::vec_slice(pools, empty)),
    N = N[empty],
    parent_vars = split_vars
  )
}

#' Record the pools a random-size stage left empty
#'
#' Kept with the sample's metadata in the shape of `add_empty_parents()`,
#' with `N` per pool and, below stage 1, the rows of each pool's parent in
#' the sample of the stage above, one per hit.
#' @param found From `stage_empty_pools()`.
#' @param previous_sample The sample of the stage above, `NULL` at stage 1.
#' @noRd
add_empty_pools <- function(records, stage, found, previous_sample) {
  if (is_null(found)) {
    return(records)
  }
  parent <- intersect(found$parent_vars, names(previous_sample))
  rows <- if (!is_null(previous_sample) && length(parent) > 0L) {
    as.data.frame(vctrs::vec_slice(
      previous_sample,
      vctrs::vec_in(previous_sample[parent], found$keys[parent])
    ))
  }
  c(
    records,
    list(list(
      stage = as.integer(stage),
      replicate = NA_integer_,
      n = nrow(found$keys),
      keys = found$keys,
      N = found$N,
      rows = rows
    ))
  )
}

#' Add a replicate's new empty pools to the carried record
#'
#' A record that is unknown on either side, `NULL`, stays unknown.
#' @param inherited The records the replicate's run started from.
#' @noRd
carry_empty_pools <- function(records, result_records, inherited, replicate) {
  if (is_null(records) || is_null(result_records)) {
    return(NULL)
  }
  added <- result_records[setdiff(
    seq_along(result_records),
    seq_along(inherited)
  )]
  c(records, tag_empty_parents(added, replicate))
}

#' @noRd
tag_empty_parents <- function(records, replicate) {
  lapply(records, function(r) {
    r$replicate <- as.integer(replicate)
    r
  })
}

#' Find candidate parents no later register can serve
#'
#' Only an all-at-once view can see the candidate population of every stage at
#' the same time, so only it can report a gap before sampling. The traversal is
#' shared by the two callers that disagree about severity: `execute()` warns
#' because a realization may still be complete, `validate_frame()` aborts
#' because the caller asked for the registers to be judged rather than sampled.
#'
#' @param previous_sample The realized sample a continuation extends. Its
#'   selected units, not the whole first register, bound what is reachable:
#'   a continuation can never descend into a unit an earlier call did not
#'   select, so reporting those as gaps is noise about work that will not
#'   happen.
#' @return A list of gap records, empty when the registers cover every
#'   candidate. `NULL` means the traversal declined to judge, leaving the
#'   message to the transition's own error.
#' @noRd
scan_incomplete_registers <- function(
  schedule,
  design,
  previous_sample = NULL
) {
  if (!identical(schedule$frame_mode, "separate_frames")) {
    return(list())
  }

  gaps <- list()
  entries <- schedule$entries
  # Candidate units must be reachable through every earlier register.
  reachable <- entries[[1]]$frame
  if (!is_null(previous_sample)) {
    seed_vars <- collect_ancestor_cluster_vars(design, entries[[1]]$stage)
    if (
      length(seed_vars) > 0 &&
        all(seed_vars %in% names(reachable)) &&
        all(seed_vars %in% names(previous_sample))
    ) {
      reachable <- tryCatch(
        dplyr::semi_join(
          reachable,
          unique(previous_sample[, seed_vars, drop = FALSE]),
          by = seed_vars
        ),
        error = function(e) reachable
      )
    }
  }

  for (i in seq_along(entries)[-1]) {
    stage_idx <- entries[[i]]$stage
    parent_vars <- collect_ancestor_cluster_vars(design, stage_idx)
    child <- entries[[i]]$frame

    # Let transition errors report missing columns.
    if (
      length(parent_vars) == 0 ||
        !all(parent_vars %in% names(child)) ||
        !all(parent_vars %in% names(reachable))
    ) {
      return(NULL)
    }

    candidates <- unique(reachable[, parent_vars, drop = FALSE])
    candidates <- slice_complete_keys(candidates, parent_vars)
    # A row whose parent id is missing serves no parent.
    child <- slice_complete_keys(child, parent_vars)
    # A stage that accepts empty parents has no gap to report.
    accepts_empty <- !identical(
      design$stages[[stage_idx]]$draw_spec$on_empty %||% "error",
      "error"
    )
    if (accepts_empty) {
      reachable <- tryCatch(
        dplyr::semi_join(child, candidates, by = parent_vars),
        error = function(e) child
      )
      next
    }
    available <- unique(child[, parent_vars, drop = FALSE])
    # Diagnostics must not pre-empt transition errors.
    missing <- tryCatch(
      dplyr::anti_join(candidates, available, by = parent_vars),
      error = function(e) NULL
    )
    if (!is_null(missing) && nrow(missing) > 0) {
      gaps[[length(gaps) + 1L]] <- list(
        stage = stage_idx,
        frame_index = entries[[i]]$frame_index,
        frame_label = entries[[i]]$frame_label,
        n = nrow(missing),
        preview = format_key_preview(missing),
        parent_vars = parent_vars
      )
    }

    reachable <- tryCatch(
      dplyr::semi_join(child, candidates, by = parent_vars),
      error = function(e) child
    )
  }

  gaps
}

#' One bullet per uncovered register, safe to hand to cli
#' @noRd
format_register_gaps <- function(design, gaps) {
  detail <- vapply(
    gaps,
    function(gap) {
      paste0(
        frame_token(gap$frame_index, gap$frame_label),
        " has no rows for ",
        gap$n,
        if (gap$n == 1L) " candidate unit of " else " candidate units of ",
        stage_token(design, gap$stage),
        ": ",
        paste(
          c(
            utils::head(gap$preview, 5L),
            if (gap$n > 5L) paste("and", gap$n - 5L, "more")
          ),
          collapse = ", "
        ),
        "."
      )
    },
    character(1)
  )
  # Escape key values before cli interpolation.
  detail <- gsub("}", "}}", gsub("{", "{{", detail, fixed = TRUE), fixed = TRUE)
  names(detail) <- rep("*", length(detail))
  detail
}

#' Warn once about candidate parents no later register can serve
#'
#' The report is diagnostic: whether a given realization is accepted is decided
#' by `link_stage_frame()`, identically in both execution forms.
#' @noRd
warn_incomplete_registers <- function(
  schedule,
  design,
  previous_sample = NULL,
  call = caller_env()
) {
  gaps <- scan_incomplete_registers(schedule, design, previous_sample)
  if (is_null(gaps) || length(gaps) == 0) {
    return(invisible(NULL))
  }

  warn_samplyr(
    c(
      "The supplied registers do not cover every candidate unit.",
      format_register_gaps(design, gaps),
      "i" = "This realization may still be complete. Execution fails only if a
             unit that is actually selected has no rows in the next register.",
      "i" = "Use {.fn validate_frame} to reject incomplete registers outright."
    ),
    class = "samplyr_warning_frame_incomplete_register",
    call = call
  )
  invisible(NULL)
}

#' Refuse candidate parents no later register can serve
#'
#' The strict counterpart of `warn_incomplete_registers()`. Explicit validation
#' judges the registers themselves, so a gap is a defect even when the seed
#' that would be used never realizes it.
#' @noRd
abort_incomplete_registers <- function(
  schedule,
  design,
  previous_sample = NULL,
  call = caller_env()
) {
  gaps <- scan_incomplete_registers(schedule, design, previous_sample)
  if (is_null(gaps) || length(gaps) == 0) {
    return(invisible(NULL))
  }

  abort_samplyr(
    c(
      "The supplied registers do not cover every candidate unit.",
      format_register_gaps(design, gaps),
      "i" = "A unit reachable at one stage must have rows in the register the
             next stage samples from.",
      "i" = "{.fn execute} warns instead and fails only on a unit it actually
             selects."
    ),
    class = "samplyr_error_frame_incomplete_register",
    call = call
  )
}

#' Read each scheduled stage's cluster ids within its strata where needed
#'
#' Units of a stratified clustered stage are always nested in their stratum.
#' When the declared ids repeat across strata of the rows the stage can
#' reach, the strata join the cluster key and are recorded in `within`. When
#' they do not, the declared key already names the same units, so the stage
#' is left as declared and frames that lack the strata still link by it.
#'
#' The rows a stage can reach are its frame linked to the stage above, as
#' `effective_register_frames()` builds them, with the keys resolved so far.
#' Rows under a parent the stage above cannot select never change a key, and
#' `nest = FALSE` is refused on exactly the frames that would gain strata.
#' A linkage failure stops resolution and is reported by validation. Only
#' scheduled stages are resolved, so a continuation keeps the key its earlier
#' stages selected by.
#' @noRd
resolve_cluster_nesting <- function(design, entries, previous_sample = NULL) {
  parent <- previous_sample
  for (entry in entries) {
    # A previous phase's sample, as the new phase reads it.
    frame <- with_phase_carried_columns(entry$frame)
    if (!is_null(parent)) {
      frame <- tryCatch(
        link_stage_frame(
          frame,
          parent,
          design,
          entry$stage,
          frame_index = entry$frame_index,
          frame_label = entry$frame_label,
          check_coverage = FALSE
        )$frame,
        error = function(e) NULL
      )
      if (is_null(frame)) {
        break
      }
    }
    design <- nest_stage_clusters(design, entry$stage, frame)
    parent <- frame
  }
  design
}
