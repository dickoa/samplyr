#' Run one stage and label anything it reports with the stage index
#'
#' A thin wrapper, so the stage body stays one expression. The selection
#' functions signal per-pool diagnostics that are meaningful only in
#' aggregate, and this is the innermost frame with the index of their stage.
#' @noRd
execute_single_stage <- function(
  frame,
  stage_spec,
  stage_num,
  previous_sample,
  previous_stage_spec = NULL,
  is_final_stage = FALSE,
  all_prior_cluster_vars = character(0),
  parent_levels = list(),
  inherited_strata = character(0),
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  call <- caller_env()
  collect_stage_events(
    # sondage rejects an invalid sample of a registered method, and the error
    # is reported to the caller as samplyr's.
    tryCatch(
      execute_single_stage_impl(
        frame = frame,
        stage_spec = stage_spec,
        stage_num = stage_num,
        previous_sample = previous_sample,
        previous_stage_spec = previous_stage_spec,
        is_final_stage = is_final_stage,
        all_prior_cluster_vars = all_prior_cluster_vars,
        parent_levels = parent_levels,
        inherited_strata = inherited_strata,
        trace_mode = trace_mode
      ),
      sondage_error_invalid_sample = function(e) {
        abort_samplyr(
          c(
            "Stage {stage_num}'s registered method returned an invalid
             sample.",
            "x" = cli_literal(conditionMessage(e))
          ),
          class = "samplyr_error_method_failed",
          parent = e,
          call = call
        )
      }
    ),
    stage = stage_num,
    draw_spec = stage_spec$draw_spec
  )
}

#' @noRd
execute_single_stage_impl <- function(
  frame,
  stage_spec,
  stage_num,
  previous_sample,
  previous_stage_spec = NULL,
  is_final_stage = FALSE,
  all_prior_cluster_vars = character(0),
  parent_levels = list(),
  inherited_strata = character(0),
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  # Only stage 1 sees the same frame in every replicate.
  if (!is_null(previous_sample)) {
    local_replicate_memo_paused()
  }
  strata_spec <- stage_spec$strata
  cluster_spec <- stage_spec$clusters
  draw_spec <- stage_spec$draw_spec
  # The parent pools a lower stage runs in, none at stage 1.
  split_vars <- character(0)

  memo_call(
    "frame_vars",
    validate_frame_vars,
    frame,
    stage_spec,
    allow_empty = !is_null(previous_sample),
    parent_cluster_vars = all_prior_cluster_vars
  )

  stage_totals <- NULL
  if (!is_null(cluster_spec)) {
    if (
      !is_null(previous_stage_spec) && !is_null(previous_stage_spec$clusters)
    ) {
      full_parent_vars <- unique(c(
        all_prior_cluster_vars,
        previous_stage_spec$clusters$vars
      ))
      split_vars <- full_parent_vars

      if (!is_null(previous_sample)) {
        attach <- attach_draw_assignments(
          frame,
          previous_sample,
          full_parent_vars
        )
        frame <- attach$frame
        split_vars <- attach$split_vars
      }

      split <- split_row_indices(frame, split_vars)
      indices_list <- split$indices
      # Qualify events by the parent cluster.
      parent_labels <- path_labels(split$key_df, split_vars, parent_levels)
      if (!is_null(strata_spec)) {
        strata_spec$label_vars <- setdiff(strata_spec$vars, split_vars)
        strata_spec$inherited_vars <- intersect(
          strata_spec$vars,
          inherited_strata
        )
      }
      # One check over all parents instead of one per parent.
      check_invariants <- !cluster_invariants_hold(
        frame,
        split_vars,
        cluster_spec$vars,
        strata_spec$vars,
        draw_spec
      )

      read_parent <- parent_table_reader(
        draw_spec,
        strata_spec,
        frame,
        split_vars
      )
      results_list <- lapply(seq_along(indices_list), function(i) {
        data <- frame[indices_list[[i]], , drop = FALSE]
        # The rows of the stage's tables that can name this parent.
        spec <- read_parent(data)
        qualify_pool_events(
          sample_clusters(
            data,
            spec$strata,
            cluster_spec,
            # Execution and previews resolve the same per-parent take.
            resolve_parent_draw_spec(spec$draw, data),
            trace_mode = trace_mode,
            check_invariants = check_invariants
          ),
          parent_labels[[i]]
        )
      })
      result <- if (length(results_list) > 0L) {
        bind_rows(lapply(results_list, function(r) r$sample))
      } else {
        # Every parent is empty, so no unit is drawn.
        vctrs::vec_cbind(
          vctrs::vec_slice(frame, integer(0)),
          data.frame(
            .weight = double(),
            .fpc = integer(),
            .sample_id = integer()
          )
        )
      }
      if (nrow(result) > 0) {
        result$.sample_id <- seq_len(nrow(result))
      }
      stage_trace <- if (identical(trace_mode, "none")) {
        NULL
      } else {
        trace_split(
          by = split_vars,
          groups = lapply(seq_along(indices_list), function(i) {
            trace_group(
              key = split$keys[[i]],
              keys = NULL,
              rows = indices_list[[i]],
              node = results_list[[i]]$trace
            )
          })
        )
      }
    } else {
      res <- sample_clusters(
        frame,
        strata_spec,
        cluster_spec,
        draw_spec,
        trace_mode = trace_mode
      )
      result <- res$sample
      stage_trace <- res$trace
    }

    stage_totals <- stage_pool_totals(
      frame,
      split_vars,
      strata_spec$vars,
      cluster_spec$vars,
      nrow(result)
    )
    if (!is_final_stage) {
      result <- unit_phase_weight(
        result,
        frame,
        unique(c(
          intersect(all_prior_cluster_vars, names(frame)),
          cluster_spec$vars
        ))
      )
    }
    if (is_final_stage) {
      cluster_vars <- cluster_spec$vars
      draw_k_cols <- stage_columns(names(result), "draw")
      draw_k_cols <- intersect(draw_k_cols, names(frame))
      ancestor_in_frame <- intersect(all_prior_cluster_vars, names(frame))
      by_vars <- unique(c(ancestor_in_frame, cluster_vars, draw_k_cols))
      join_cols <- c(by_vars, ".weight", ".fpc", ".sample_id")
      if (".draw" %in% names(result)) {
        join_cols <- c(join_cols, ".draw")
      }
      if (".certainty" %in% names(result)) {
        join_cols <- c(join_cols, ".certainty")
      }
      if (".reserve" %in% names(result)) {
        join_cols <- c(join_cols, ".reserve")
      }
      if (".zone" %in% names(result)) {
        join_cols <- c(join_cols, ".zone")
      }
      if (".variance_stratum" %in% names(result)) {
        join_cols <- c(join_cols, ".variance_stratum")
      }
      cluster_data <- result[, join_cols, drop = FALSE]
      result <- dplyr::inner_join(
        frame,
        cluster_data,
        by = by_vars,
        relationship = "many-to-many"
      )
    }
  } else if (
    !is_null(previous_stage_spec) && !is_null(previous_stage_spec$clusters)
  ) {
    full_parent_vars <- unique(c(
      all_prior_cluster_vars,
      previous_stage_spec$clusters$vars
    ))
    split_vars <- full_parent_vars

    if (!is_null(previous_sample)) {
      attach <- attach_draw_assignments(
        frame,
        previous_sample,
        full_parent_vars
      )
      frame <- attach$frame
      split_vars <- attach$split_vars
    }

    if (!is_null(strata_spec)) {
      strata_spec$label_vars <- setdiff(strata_spec$vars, split_vars)
      strata_spec$inherited_vars <- intersect(
        strata_spec$vars,
        inherited_strata
      )
    }
    res <- sample_within_clusters(
      frame,
      strata_spec,
      draw_spec,
      split_vars,
      trace_mode = trace_mode,
      levels = parent_levels
    )
    result <- res$sample
    stage_trace <- res$trace
  } else {
    res <- sample_units(
      frame,
      strata_spec,
      draw_spec,
      trace_mode = trace_mode
    )
    result <- res$sample
    stage_trace <- res$trace
  }
  if (is_null(stage_totals)) {
    stage_totals <- stage_pool_totals(
      frame,
      split_vars,
      strata_spec$vars,
      character(0),
      nrow(result)
    )
  }

  result$.stage <- rep.int(stage_num, nrow(result))
  check_selected_chances(result$.weight, stage_num, draw_spec$method)

  stage_weight_col <- stage_column("weight", stage_num)
  result[[stage_weight_col]] <- result$.weight

  stage_fpc_col <- stage_column("fpc", stage_num)
  result[[stage_fpc_col]] <- result$.fpc
  result$.fpc <- NULL

  if (".draw" %in% names(result)) {
    stage_draw_col <- stage_column("draw", stage_num)
    result[[stage_draw_col]] <- result$.draw
    result$.draw <- NULL
  }

  if (".certainty" %in% names(result)) {
    stage_cert_col <- stage_column("certainty", stage_num)
    result[[stage_cert_col]] <- result$.certainty
    result$.certainty <- NULL
  }

  if (".reserve" %in% names(result)) {
    result[[stage_column("reserve", stage_num)]] <- result$.reserve
    result$.reserve <- NULL
  }

  if (".zone" %in% names(result)) {
    result[[stage_column("zone", stage_num)]] <- result$.zone
    result$.zone <- NULL
  }

  if (".variance_stratum" %in% names(result)) {
    result[[stage_column(
      "variance_stratum",
      stage_num
    )]] <- result$.variance_stratum
    result$.variance_stratum <- NULL
  }

  if (!is_null(previous_sample) && ".weight" %in% names(previous_sample)) {
    result <- compound_stage_weights(
      result,
      previous_sample,
      parent_vars = all_prior_cluster_vars,
      call = rlang::current_env()
    )
    check_compound_weights(result$.weight)
  }

  # Keep sample IDs unique after cluster expansion.
  result$.sample_id <- seq_len(nrow(result))
  # Return the frame used by trace row indices.
  list(
    sample = result,
    trace = stage_trace,
    frame = frame,
    stage_totals = stage_totals,
    empty_pools = stage_empty_pools(
      frame,
      result,
      draw_spec,
      split_vars,
      strata_spec$vars,
      cluster_spec$vars
    )
  )
}

#' What one stage executed: its pools, the units in them, the units selected
#'
#' A lower stage is run once per selected parent, and only the pools capped in
#' that run are reported. These totals come from the stage's own linked frame
#' and result, so the census test covers the entire stage. Pools are parent by
#' stratum, units are rows or, at a clustered stage, distinct clusters within
#' their parent.
#' @noRd
stage_pool_totals <- function(
  frame,
  split_vars,
  strata_vars,
  cluster_vars,
  n_selected
) {
  sizes <- memo_call(
    "pool_sizes",
    stage_pool_sizes,
    frame,
    split_vars,
    strata_vars,
    cluster_vars
  )
  c(sizes, list(n_actual = n_selected))
}

#' @noRd
stage_pool_sizes <- function(frame, split_vars, strata_vars, cluster_vars) {
  distinct_rows <- function(vars) {
    if (length(vars) == 0L) {
      return(if (nrow(frame) > 0L) 1L else 0L)
    }
    length(unique_key_loc(frame, vars))
  }
  list(
    n_pools = distinct_rows(c(split_vars, strata_vars)),
    n_available = if (length(cluster_vars) > 0L) {
      distinct_rows(c(split_vars, cluster_vars))
    } else {
      nrow(frame)
    }
  )
}

#' Detect columns to copy forward from a previous stage
#' @noRd
find_carry_forward_cols <- function(previous_sample) {
  nms <- names(previous_sample)
  c(
    stage_columns(nms, "weight"),
    stage_columns(nms, "draw"),
    stage_columns(nms, "fpc"),
    stage_columns(nms, "certainty"),
    stage_columns(nms, "reserve"),
    stage_columns(nms, "zone"),
    stage_columns(nms, "variance_stratum"),
    intersect(".panel", nms),
    intersect("._prev_phase_weight", nms)
  )
}

#' @noRd
attach_draw_assignments <- function(
  frame,
  previous_sample,
  cluster_vars_prev,
  call = caller_env()
) {
  prev_draw_cols <- stage_columns(names(previous_sample), "draw")
  split_vars <- cluster_vars_prev
  if (length(prev_draw_cols) == 0) {
    return(list(frame = frame, split_vars = split_vars))
  }

  draw_assignments <- unique(
    previous_sample[, c(cluster_vars_prev, prev_draw_cols), drop = FALSE]
  )
  # In a listing that names the draws, each draw has separate rows. Without
  # them, every draw of a unit samples all of its rows.
  given <- intersect(prev_draw_cols, names(frame))
  if (length(given) > 0L) {
    check_listed_draws(
      frame,
      draw_assignments,
      cluster_vars_prev,
      given,
      call = call
    )
  }

  # Do not collide with a user `.row_id` column.
  pos <- free_column_name(frame, ".row_id")
  frame[[pos]] <- seq_len(nrow(frame))
  frame <- dplyr::left_join(
    frame,
    draw_assignments,
    by = c(cluster_vars_prev, given),
    relationship = "many-to-many"
  )
  frame <- frame[order(frame[[pos]]), , drop = FALSE]
  frame[[pos]] <- NULL

  split_vars <- c(cluster_vars_prev, prev_draw_cols)
  list(frame = frame, split_vars = split_vars)
}

#' The draws a continuation's first listing names, checked without drawing
#'
#' `validate_frame()` runs the check `attach_draw_assignments()` makes at
#' selection, on the stage's effective frame.
#' @noRd
check_register_draws <- function(
  frame,
  previous_sample,
  design,
  stage_idx,
  call = caller_env()
) {
  parents <- collect_ancestor_cluster_vars(design, stage_idx)
  given <- intersect(
    stage_columns(names(previous_sample), "draw"),
    names(frame)
  )
  if (
    length(given) == 0L ||
      length(parents) == 0L ||
      !all(parents %in% names(frame))
  ) {
    return(invisible(NULL))
  }
  check_listed_draws(
    frame,
    unique(previous_sample[, c(parents, given), drop = FALSE]),
    parents,
    given,
    call = call
  )
}

#' Stop with an error for a listing whose draws are not the draws of its units
#'
#' A row under a draw its unit did not have would be sampled as a separate
#' draw. If a unit were listed under some of its draws only, the others would
#' be empty, although the unit is not.
#' @noRd
check_listed_draws <- function(
  frame,
  draw_assignments,
  cluster_vars,
  given,
  call = caller_env()
) {
  keys <- c(cluster_vars, given)
  listed <- vctrs::vec_unique(frame[keys])
  drawn <- vctrs::vec_unique(draw_assignments[keys])
  unknown <- vctrs::vec_slice(listed, !vctrs::vec_in(listed, drawn))
  if (nrow(unknown) > 0L) {
    abort_samplyr(
      c(
        "The listing has {nrow(unknown)} draw{?s} that {?was/were} not made at
         the previous stage.",
        "x" = "Keyed on {.field {keys}}:
               {format_pool_sample(format_key_preview(unknown))}.",
        "i" = "Keep the {.field {given}} values of the sample."
      ),
      class = "samplyr_error_frame_draws",
      call = call
    )
  }
  in_listing <- vctrs::vec_in(drawn[cluster_vars], listed[cluster_vars])
  unlisted <- vctrs::vec_slice(
    drawn,
    in_listing & !vctrs::vec_in(drawn, listed)
  )
  if (nrow(unlisted) > 0L) {
    abort_samplyr(
      c(
        "{nrow(unlisted)} draw{?s} of a listed unit {?has/have} no rows in
         the listing.",
        "x" = "Keyed on {.field {keys}}:
               {format_pool_sample(format_key_preview(unlisted))}.",
        "i" = "With {.field {given}}, the listing must have rows for every draw
               of a listed unit. Without {.field {given}}, each unit is listed
               once, and its rows are sampled for every draw."
      ),
      class = "samplyr_error_frame_draws",
      call = call
    )
  }
  invisible(NULL)
}

#' Stop with an error for a selected unit with an inclusion probability of
#' zero
#'
#' A unit selected with probability zero has an infinite weight, which no
#' estimator accepts. The built-in methods never select one, so it
#' comes from a registered method's `sample_fn` or from a defect. Every
#' route to a stage's selection passes here: execution, continuation and
#' replay.
#' @noRd
check_selected_chances <- function(weight, stage, method, call = caller_env()) {
  bad <- is.na(weight) | !is.finite(weight) | weight <= 0
  if (!any(bad)) {
    return(invisible(NULL))
  }
  n <- sum(bad)
  abort_samplyr(
    c(
      "At stage {stage}, {n} selected unit{?s} {?has/have} an invalid weight.",
      "x" = "Each selected unit must have a finite, positive weight.",
      "i" = if (startsWith(method, "pps_") || startsWith(method, "balanced_")) {
        "Method {.val {method}} returned {?it/them}. Check the sample function
         given to {.fn sondage::register_method}."
      }
    ),
    class = "samplyr_error_selected_weight_invalid",
    call = call
  )
}
