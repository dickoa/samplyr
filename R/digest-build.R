#' Assemble the frame digest of a design execution
#'
#' Turns the selection traces captured during the stage loop into the
#' versioned execution manifest attached under metadata$frame_digest.
#' Assembly is observational: it reads traces, frames, and the design,
#' performs no selection, and consumes no random numbers.
#'
#' @param design The executed sampling design.
#' @param stage_ids Integer stage numbers, aligned with the traces.
#' @param stage_traces One trace tree per stage (NULL for stages that
#'   were never reached because an earlier stage selected nothing).
#' @param stage_frames The frame each stage actually selected from
#'   (post subsetting and draw-assignment attachment).
#' @param input_frames The frames as supplied per stage, before
#'   stage subsetting.
#' @param mode "summary" or "full".
#' @param sample The realized sample rows, used only to attach a
#'   verified sample_row locator to the final-stage trace.
#' @param depth How many reached stages to build. A replicated execution
#'   passes the prefix its merge can still keep. A shorter build has no
#'   sample_row locator, which belongs to the last reached stage, and
#'   records the reached count in its `reached_stages` attribute.
#' @param validate Whether to validate the digest. A replicated execution
#'   validates only the merged digest, which contains every stage it keeps.
#' @noRd
build_frame_digest <- function(
  design,
  stage_ids,
  stage_traces,
  stage_frames,
  input_frames,
  mode,
  sample = NULL,
  depth = Inf,
  validate = TRUE
) {
  reached <- which(!vapply(stage_traces, is_null, logical(1)))
  stage_ids <- stage_ids[reached]
  stage_traces <- stage_traces[reached]
  stage_frames <- stage_frames[reached]
  input_frames <- input_frames[reached]

  frames_reg <- memo_call(
    "digest_frames",
    build_digest_frames,
    design,
    input_frames
  )

  n_built <- min(length(stage_ids), depth)
  stages_out <- vector("list", n_built)
  parent_registry <- NULL
  for (pos in seq_len(n_built)) {
    built <- build_digest_stage(
      design = design,
      stage_idx = stage_ids[pos],
      pos = pos,
      trace = stage_traces[[pos]],
      frame = stage_frames[[pos]],
      frame_ref = frames_reg$ref[pos],
      parent_registry = parent_registry,
      mode = mode
    )
    stage_rec <- built$stage
    registry <- built$registry

    # Resolve unselected-parent pools only from a shared universe frame.
    if (
      pos > 1L &&
        frames_reg$ref[pos] == frames_reg$ref[1] &&
        identical(stages_out[[pos - 1L]]$scope, "universe") &&
        identical(stages_out[[pos - 1L]]$unit_level, "cluster") &&
        identical(
          stages_out[[pos - 1L]]$chance_kind,
          "inclusion_probability"
        )
    ) {
      expanded <- tryCatch(
        expand_stage_universe(
          design = design,
          stage_idx = stage_ids[pos],
          stage = stage_rec,
          frame = input_frames[[pos]],
          parent_registry = parent_registry,
          registry = registry
        ),
        # An unresolvable stage keeps its eligible-only pools.
        samplyr_exante_unresolvable = function(e) NULL
      )
      if (!is_null(expanded)) {
        stage_rec <- expanded$stage
        registry <- expanded$registry
      }
    }
    stages_out[[pos]] <- stage_rec
    parent_registry <- registry
  }

  if (
    !is_null(sample) &&
      length(stages_out) > 0 &&
      n_built == length(stage_ids)
  ) {
    stages_out[[length(stages_out)]] <- attach_sample_rows(
      stages_out,
      design,
      sample
    )
  }

  digest <- new_frame_digest(
    frames = frames_reg$records,
    stages = stages_out,
    privacy = digest_privacy(mode = mode),
    # A shortened build may record frames of stages it did not build.
    status = if (n_built < length(stage_ids)) "partial" else "complete"
  )
  if (validate) {
    validate_frame_digest(digest)
  }
  if (n_built < length(stage_ids)) {
    attr(digest, "reached_stages") <- length(stage_ids)
  }
  digest
}

#' Frame registry: one record per distinct supplied frame
#' @noRd
build_digest_frames <- function(design, input_frames) {
  reqs <- design_requirements(design)
  req_df <- if (length(reqs) == 0) {
    data.frame(column = character(0), role = character(0), stage = integer(0))
  } else {
    data.frame(
      column = vapply(reqs, function(r) r$name, character(1)),
      role = vapply(reqs, function(r) r$role, character(1)),
      stage = vapply(reqs, function(r) as.integer(r$stage), integer(1))
    )
  }

  # Hash each distinct frame once.
  hashes <- character(length(input_frames))
  for (i in seq_along(input_frames)) {
    seen <- NA_integer_
    for (j in seq_len(i - 1L)) {
      if (identical(input_frames[[j]], input_frames[[i]])) {
        seen <- j
        break
      }
    }
    hashes[i] <- if (is.na(seen)) {
      frame_content_hash(input_frames[[i]])
    } else {
      hashes[seen]
    }
  }
  uniq_pos <- which(!duplicated(hashes))
  ref <- match(hashes, hashes[uniq_pos])

  records <- lapply(seq_along(uniq_pos), function(j) {
    pos <- uniq_pos[j]
    frame <- input_frames[[pos]]
    role_cols <- intersect(unique(req_df$column), names(frame))
    roles <- req_df[req_df$column %in% names(frame), , drop = FALSE]
    rownames(roles) <- NULL
    new_digest_frame(
      frame_id = j,
      fingerprint_exact = hashes[pos],
      fingerprint_roles = if (length(role_cols) > 0) {
        frame_content_hash(frame, columns = role_cols)
      } else {
        NULL
      },
      n_rows = nrow(frame),
      roles = roles,
      # A population frame is passed to the first executed stage only.
      scope = if (pos == 1L) "universe" else "eligible"
    )
  })
  list(records = records, ref = ref)
}

#' Flatten a stage trace tree into pool records with global row maps
#'
#' Composes the `rows` mappings down the tree so each pool leaf comes
#' back with the stage-frame rows of its members (input order) and,
#' below a clusters node, the descendant count per member.
#' @noRd
flatten_stage_trace <- function(node, row_map, sizes = NULL) {
  switch(
    node$type,
    pool = list(list(leaf = node, rows = row_map, sizes = sizes)),
    split = {
      out <- lapply(node$groups, function(g) {
        flatten_stage_trace(
          g$node,
          row_map[g$rows],
          if (is_null(sizes)) NULL else sizes[g$rows]
        )
      })
      if (length(out) == 0) list() else do.call(c, out)
    },
    clusters = flatten_stage_trace(
      node$node,
      row_map[node$first_rows],
      sizes = node$sizes
    )
  )
}

#' Canonical ancestry key strings for frame rows
#' @noRd
digest_path_keys <- function(frame, rows, vars, call = caller_env()) {
  if (length(vars) == 1L) {
    values <- frame[[vars]][rows]
    check_key_precision(values, vars, call = call)
    return(key_value_text(values))
  }
  make_group_key(frame[rows, vars, drop = FALSE], vars, call = call)
}

#' Occurrence counter for a selected-unit vector (1, then 2 for the
#' second hit of the same unit, ...)
#' @noRd
occurrence_index <- function(unit_ids) {
  if (anyDuplicated(unit_ids) == 0L) {
    return(rep(1L, length(unit_ids)))
  }
  as.integer(stats::ave(seq_along(unit_ids), unit_ids, FUN = seq_along))
}

#' @noRd
build_digest_stage <- function(
  design,
  stage_idx,
  pos,
  trace,
  frame,
  frame_ref,
  parent_registry,
  mode
) {
  stage_spec <- design$stages[[stage_idx]]
  draw_spec <- stage_spec$draw_spec
  strata_vars <- stage_spec$strata$vars
  cluster_vars <- stage_spec$clusters$vars
  is_cluster <- !is_null(cluster_vars)
  ancestor_vars <- intersect(
    collect_ancestor_cluster_vars(design, stage_idx),
    names(frame)
  )

  records <- flatten_stage_trace(trace, seq_len(nrow(frame)))
  if (length(records) == 0) {
    abort_internal(
      "Stage {stage_idx} produced no selection pools."
    )
  }

  # Map executed pool vectors back to input row order.
  for (i in seq_along(records)) {
    r <- records[[i]]
    perm <- r$leaf$perm
    records[[i]]$exec_rows <- if (is_null(perm)) r$rows else r$rows[perm]
    records[[i]]$exec_sizes <- if (is_null(r$sizes)) {
      NULL
    } else if (is_null(perm)) {
      r$sizes
    } else {
      r$sizes[perm]
    }
  }

  # Without its selections, a stage-1 trace is the same in every replicate.
  unselected <- lapply(records, function(r) {
    r$leaf$selected <- NULL
    r
  })
  skeleton <- if (pos == 1L) {
    memo_call(
      "digest_stage_skeleton",
      digest_stage_skeleton,
      design,
      stage_idx,
      pos,
      unselected,
      frame,
      parent_registry,
      mode
    )
  } else {
    digest_stage_skeleton(
      design,
      stage_idx,
      pos,
      unselected,
      frame,
      parent_registry,
      mode
    )
  }
  chance_kind <- skeleton$chance_kind
  registry <- skeleton$registry
  unit_ids_by_pool <- skeleton$unit_ids_by_pool
  pools <- skeleton$pools
  pools$n_realized <- vapply(
    records,
    function(r) length(r$leaf$selected),
    integer(1)
  )

  sel_by_pool <- lapply(records, function(r) r$leaf$selected)
  n_sel <- lengths(sel_by_pool)
  selected <- NULL
  if (sum(n_sel) > 0L) {
    unit_ids <- if (!is_null(unit_ids_by_pool)) {
      Map(function(ids, sel) ids[sel], unit_ids_by_pool, sel_by_pool)
    } else {
      lapply(sel_by_pool, as.integer)
    }
    selected <- data.frame(
      pool_id = rep.int(seq_along(records), n_sel),
      unit_id = unlist(unit_ids, use.names = FALSE),
      occurrence = if (identical(chance_kind, "inclusion_probability")) {
        rep(1L, sum(n_sel))
      } else {
        unlist(lapply(unit_ids, occurrence_index), use.names = FALSE)
      }
    )
    if (!is_null(registry)) {
      # Store only selected cluster ancestry used by continuation.
      selected$key <- names(registry)[selected$unit_id]
    }
  }

  stage <- new_digest_stage(
    stage_id = stage_idx,
    frame_ref = frame_ref,
    unit_level = if (is_cluster) "cluster" else "element",
    scope = if (pos == 1L) "universe" else "eligible",
    chance_kind = chance_kind,
    probabilities = draw_spec$method_probabilities,
    order_kind = skeleton$order_kind,
    storage = skeleton$storage,
    pools = pools,
    units = skeleton$units,
    chance_distribution = skeleton$chance_distribution,
    selected = selected,
    strata = strata_vars,
    diagnostics = build_stage_diagnostics(
      draw_spec,
      frame,
      records,
      is_cluster = is_cluster,
      ancestor_vars = ancestor_vars,
      cluster_vars = cluster_vars
    )
  )
  list(stage = stage, registry = registry)
}

#' The part of a digest stage that does not depend on the selections
#'
#' `records` are the flattened pools without their `selected` vectors. The
#' pools have an `n_realized` placeholder, which the caller fills.
#' @noRd
digest_stage_skeleton <- function(
  design,
  stage_idx,
  pos,
  records,
  frame,
  parent_registry,
  mode
) {
  stage_spec <- design$stages[[stage_idx]]
  strata_vars <- stage_spec$strata$vars
  cluster_vars <- stage_spec$clusters$vars
  is_cluster <- !is_null(cluster_vars)
  ancestor_vars <- intersect(
    collect_ancestor_cluster_vars(design, stage_idx),
    names(frame)
  )

  first_leaf <- records[[1]]$leaf
  chance_kind <- first_leaf$chance_kind
  order_kind <- first_leaf$order_kind

  # Record NA values of `chance` as unavailable rather than inventing values.
  unavailable <- vapply(
    records,
    function(r) anyNA(r$leaf$chance),
    logical(1)
  )
  is_const <- vapply(
    records,
    function(r) {
      digest_pool_is_constant(
        chance_kind,
        r$leaf$chance,
        stage_spec$draw_spec,
        r$leaf$cert_rule
      )
    },
    logical(1)
  )
  storage <- if (is_cluster) {
    "units"
  } else if (all(is_const)) {
    "constant"
  } else if (identical(mode, "full")) {
    "units"
  } else {
    "quantiles"
  }

  pool_first_rows <- vapply(
    records,
    function(r) r$rows[1],
    integer(1)
  )

  # Only cluster stages retain a parent unit registry.
  parent_unit <- rep(NA_integer_, length(records))
  if (pos > 1L && length(ancestor_vars) > 0 && !is_null(parent_registry)) {
    keys <- digest_path_keys(frame, pool_first_rows, ancestor_vars)
    parent_unit <- unname(parent_registry[keys])
    if (anyNA(parent_unit)) {
      abort_internal(
        "Stage {stage_idx} pools reference parents that stage
         {stage_idx - 1L} did not record."
      )
    }
  }

  # Qualify WR parent pools by draw occurrence.
  occurrence <- NULL
  draw_cols <- stage_columns(names(frame), "draw")
  if (pos > 1L && length(draw_cols) > 0) {
    draw_col <- draw_cols[
      order(stage_column_stage(draw_cols, "draw"))
    ]
    draw_col <- draw_col[length(draw_col)]
    occ <- frame[[draw_col]][pool_first_rows]
    if (!anyNA(occ)) {
      occurrence <- as.integer(occ)
    }
  }
  pools <- digest_pool_table(
    pool_id = seq_along(records),
    parent_unit = as.integer(parent_unit),
    frame = frame,
    first_rows = pool_first_rows,
    strata_vars = strata_vars,
    N = vapply(records, function(r) as.integer(r$leaf$N), integer(1)),
    n_target = vapply(
      records,
      function(r) as.double(r$leaf$n_target),
      numeric(1)
    ),
    n_reserve = if (!is_null(stage_spec$draw_spec$reserve)) {
      vapply(
        records,
        function(r) as.integer(r$leaf$n_reserve %||% 0L),
        integer(1)
      )
    },
    n_expected = vapply(
      records,
      function(r) {
        chance <- r$leaf$chance
        if (length(chance) == 1L && r$leaf$N > 1L) {
          chance * r$leaf$N
        } else {
          sum(chance)
        }
      },
      numeric(1)
    ),
    n_realized = NA_integer_,
    scope = if (pos == 1L) "universe" else "eligible",
    chance_status = ifelse(
      unavailable,
      "unavailable",
      if (identical(storage, "quantiles")) "summarized" else "executed"
    ),
    parent_occurrence = occurrence
  )
  if (identical(storage, "constant")) {
    pools$chance <- vapply(
      records,
      function(r) {
        if (anyNA(r$leaf$chance)) {
          NA_real_
        } else if (r$leaf$N == 0) {
          0
        } else {
          r$leaf$chance[1]
        }
      },
      numeric(1)
    )
  }

  units <- NULL
  registry <- NULL
  unit_ids_by_pool <- NULL
  if (identical(storage, "units")) {
    counts <- vapply(records, function(r) as.integer(r$leaf$N), integer(1))
    ends <- cumsum(counts)
    starts <- ends - counts + 1L
    unit_ids_by_pool <- lapply(seq_along(records), function(i) {
      seq.int(starts[i], length.out = counts[i])
    })
    chance_all <- unlist(
      lapply(records, function(r) r$leaf$chance),
      use.names = FALSE
    )
    units <- digest_unit_table(
      unit_id = seq_len(sum(counts)),
      pool_id = rep.int(seq_along(records), counts),
      counts = counts,
      chance = chance_all,
      is_certainty = unit_certainty_flags(
        chance_kind,
        chance_all,
        stage_spec$draw_spec,
        lapply(records, function(r) r$leaf$cert_rule),
        counts
      )
    )
    if (is_cluster) {
      units$n_descendants <- as.integer(unlist(
        lapply(records, function(r) r$exec_sizes),
        use.names = FALSE
      ))
      # Register full ancestry for the next stage.
      key_vars <- c(ancestor_vars, cluster_vars)
      all_exec_rows <- unlist(
        lapply(records, function(r) r$exec_rows),
        use.names = FALSE
      )
      registry <- setNames(
        units$unit_id,
        digest_path_keys(frame, all_exec_rows, key_vars)
      )
    }
  }

  chance_distribution <- NULL
  if (identical(storage, "quantiles")) {
    chance_distribution <- memo_call(
      paste0("quantile_bins_", pos),
      digest_quantile_bins,
      chance_by_pool = lapply(records, function(r) r$leaf$chance),
      pool_ids = seq_along(records),
      pool_sizes = pools$N
    )
  }

  list(
    chance_kind = chance_kind,
    order_kind = order_kind,
    storage = storage,
    pools = pools,
    units = units,
    registry = registry,
    unit_ids_by_pool = unit_ids_by_pool,
    chance_distribution = chance_distribution
  )
}

#' Attach a verified sample_row locator to the final-stage trace
#'
#' Sample rows of an element final stage are the concatenation of the
#' per-pool selections in trace order, so the locator is positional.
#' It is attached only after that correspondence is verified against
#' the sample's own pool-identity columns: per-row stratum values, and
#' the parent ancestry through the previous stage's selected keys. On any
#' mismatch the trace has no locator, so a wrong one is never attached.
#' @noRd
attach_sample_rows <- function(stages, design, sample) {
  stage <- stages[[length(stages)]]
  sel <- stage$selected
  if (
    is_null(sel) ||
      !identical(stage$unit_level, "element") ||
      nrow(sel) != nrow(sample)
  ) {
    return(stage)
  }
  pools <- stage$pools
  block_pool <- match(sel$pool_id, pools$pool_id)

  for (v in stage$strata %||% character(0)) {
    if (!v %in% names(sample)) {
      return(stage)
    }
    if (
      !identical(
        as.character(sample[[v]]),
        as.character(pools[[v]][block_pool])
      )
    ) {
      return(stage)
    }
  }

  if (length(stages) > 1L && !all(is.na(pools$parent_unit))) {
    prev <- stages[[length(stages) - 1L]]
    prev_sel <- prev$selected
    ancestor_vars <- collect_ancestor_cluster_vars(
      design,
      stage$stage_id
    )
    if (
      is_null(prev_sel) ||
        !"key" %in% names(prev_sel) ||
        !all(ancestor_vars %in% names(sample))
    ) {
      return(stage)
    }
    key_of_unit <- prev_sel$key[
      match(pools$parent_unit, prev_sel$unit_id)
    ]
    expected <- key_of_unit[block_pool]
    actual <- digest_path_keys(
      sample,
      seq_len(nrow(sample)),
      ancestor_vars
    )
    if (!identical(actual, expected)) {
      return(stage)
    }
  }

  sel$sample_row <- seq_len(nrow(sel))
  stage$selected <- sel
  stage
}

#' Group rows by value, identified by their digest key
#'
#' Groups follow first appearance, as `split()` on a factor of the keys
#' would, but keys are built for each distinct group rather than for every
#' row. Values that differ yet share a key, such as two doubles printing
#' alike, share one group, as they did when rows were grouped by key.
#' @noRd
group_rows_by_key <- function(df, key_of) {
  loc <- vctrs::vec_group_loc(df)
  key <- key_of(loc$key)
  rows <- loc$loc
  if (anyDuplicated(key)) {
    rows <- lapply(
      split(rows, factor(key, levels = unique(key))),
      function(r) sort(unlist(r, use.names = FALSE))
    )
    key <- unique(key)
  }
  list(key = key, rows = unname(rows))
}

#' Resolve a stage's unreached pools from the universe frame
#'
#' Enumerates every parent x strata pool of the stage over the full
#' frame and, for pools the execution never reached (their parent was
#' not selected), resolves the inclusion probabilities or expected numbers
#' of hits under the design: the allocation from the draw specification,
#' and the first-order values from the formulas of the selection engine.
#' Resolution stops with an error whenever the value of a pool cannot be
#' determined without running the selection (per-stratum allocation tables,
#' control ordering or element values that are not constant). The caller
#' then keeps the eligible-only stage.
#'
#' Resolved pools have `chance_status` "design_resolved", scope
#' "universe", and n_realized 0. The stage scope becomes "universe".
#' @noRd
expand_stage_universe <- function(
  design,
  stage_idx,
  stage,
  frame,
  parent_registry,
  registry
) {
  spec <- design$stages[[stage_idx]]
  draw_spec <- spec$draw_spec
  strata_vars <- spec$strata$vars
  cluster_vars <- spec$clusters$vars
  is_cluster <- !is_null(cluster_vars)
  ancestor_vars <- collect_ancestor_cluster_vars(design, stage_idx)

  resolvable <- length(ancestor_vars) > 0 &&
    all(c(ancestor_vars, strata_vars, cluster_vars) %in% names(frame)) &&
    identical(stage$order_kind, "input") &&
    is_null(spec$strata$alloc) &&
    is_null(draw_spec$min_n) &&
    is_null(draw_spec$max_n) &&
    !is.data.frame(draw_spec$n) &&
    !is.data.frame(draw_spec$frac) &&
    !is.data.frame(draw_spec$certainty_size) &&
    !is.data.frame(draw_spec$certainty_prop) &&
    length(draw_spec$n %||% 1) == 1 &&
    length(draw_spec$frac %||% 1) == 1 &&
    is_null(names(draw_spec$n)) &&
    is_null(names(draw_spec$frac)) &&
    # A certainty plan's takes come from the plan at selection.
    is_null(draw_spec$certainty_plan) &&
    (identical(stage$storage, "units") ||
      identical(stage$storage, "constant"))
  if (!resolvable) {
    abort_unresolvable(
      paste(
        "The sizes or first-order values of the stage",
        "are not determined by the design before the draw."
      )
    )
  }
  mos <- draw_spec$mos
  if (!is_null(mos) && !mos %in% names(frame)) {
    abort_unresolvable("The frame does not contain the measure of size.")
  }

  ancestry <- vctrs::new_data_frame(
    stats::setNames(
      lapply(ancestor_vars, function(v) frame[[v]]),
      ancestor_vars
    )
  )
  ancestry_first <- unique_key_loc(frame, ancestor_vars)
  parent_first <- unname(parent_registry[
    digest_path_keys(frame, ancestry_first, ancestor_vars)
  ])
  if (anyNA(parent_first)) {
    abort_unresolvable(
      paste(
        "The frame contains parent units that",
        "the previous stage did not record."
      )
    )
  }
  parent_all <- parent_first[vctrs::vec_group_id(ancestry)]

  frame_pool_keys <- vctrs::new_data_frame(list(.parent = parent_all))
  executed_pool_keys <- data.frame(.parent = stage$pools$parent_unit)
  pool_vars <- ".parent"
  if (!is_null(strata_vars)) {
    frame_pool_keys[strata_vars] <- frame[strata_vars]
    executed_pool_keys[strata_vars] <- stage$pools[strata_vars]
    pool_vars <- c(pool_vars, strata_vars)
  }
  pooled <- group_rows_by_key(frame_pool_keys, function(k) {
    make_group_key(k, pool_vars)
  })
  groups <- stats::setNames(pooled$rows, pooled$key)
  executed_key <- make_group_key(executed_pool_keys, pool_vars)
  new_keys <- setdiff(names(groups), executed_key)
  if (length(new_keys) == 0) {
    return(list(stage = stage, registry = registry))
  }

  pools <- stage$pools
  units <- stage$units
  next_pool <- max(pools$pool_id) + 1L
  first_rows <- first_row_indices_by_group(groups[new_keys])

  make_pools <- function(
    N,
    n_target,
    n_expected,
    chance = NULL,
    n_reserve = NULL
  ) {
    out <- digest_pool_table(
      pool_id = seq.int(next_pool, length.out = length(new_keys)),
      parent_unit = parent_all[first_rows],
      frame = frame,
      first_rows = first_rows,
      strata_vars = strata_vars,
      N = N,
      n_target = n_target,
      n_reserve = n_reserve,
      n_expected = n_expected,
      n_realized = 0L,
      scope = "universe",
      chance_status = "design_resolved"
    )
    if (!is_null(chance)) {
      out$chance <- chance
    }
    out
  }

  if (!is_cluster) {
    # Unreached element pools are resolved here only without a MOS or a
    # certainty rule, which can make the first-order values vary in a pool.
    if (
      !is_null(mos) ||
        !is_null(draw_spec$certainty_size) ||
        !is_null(draw_spec$certainty_prop)
    ) {
      abort_unresolvable(
        paste(
          "The first-order values of the elements vary within",
          "a pool that the realization did not reach."
        )
      )
    }
    N_vec <- lengths(groups[new_keys])
    sizes <- unique(N_vec)
    by_size <- lapply(sizes, function(N) {
      resolve_pool_chance(draw_spec, NULL, N)
    })
    value <- vapply(
      by_size,
      function(r) r$chance[1],
      numeric(1)
    )[match(N_vec, sizes)]
    reserve_vec <- if (!is_null(draw_spec$reserve)) {
      vapply(by_size, function(r) r$n_reserve %||% 0L, integer(1))[
        match(N_vec, sizes)
      ]
    }
    random_size <- is_random_size_method(draw_spec)
    n_target <- if (
      random_size &&
        !is.null(draw_spec$n) &&
        is.numeric(draw_spec$n) &&
        length(draw_spec$n) == 1L
    ) {
      rep(as.double(draw_spec$n), length(N_vec))
    } else if (
      random_size &&
        !is.null(draw_spec$frac) &&
        is.numeric(draw_spec$frac) &&
        length(draw_spec$frac) == 1L
    ) {
      as.double(N_vec * draw_spec$frac)
    } else if (!is.null(draw_spec$n)) {
      rep(as.double(draw_spec$n), length(N_vec))
    } else {
      vapply(
        N_vec,
        function(N) {
          as.double(round_sample_size(
            N * draw_spec$frac,
            draw_spec$round %||% "up"
          ))
        },
        numeric(1)
      )
    }
    stage$pools <- rbind(
      pools,
      make_pools(
        N_vec,
        n_target,
        value * N_vec,
        chance = value,
        n_reserve = reserve_vec
      )
    )
    rownames(stage$pools) <- NULL
    stage$scope <- "universe"
    return(list(stage = stage, registry = registry))
  }

  next_unit <- if (is_null(units)) 1L else max(units$unit_id) + 1L
  child_vars <- c(ancestor_vars, cluster_vars)
  pool_rows <- groups[new_keys]
  rows <- unlist(pool_rows, use.names = FALSE)
  pool_of_row <- rep.int(seq_along(new_keys), lengths(pool_rows))
  child_frame <- vctrs::new_data_frame(c(
    list(.pool = pool_of_row),
    stats::setNames(
      lapply(child_vars, function(v) frame[[v]][rows]),
      child_vars
    )
  ))
  # Units follow their pool, then their first row inside it.
  unit_keys <- NULL
  children <- group_rows_by_key(child_frame, function(k) {
    unit_keys <<- digest_path_keys(k, seq_len(nrow(k)), child_vars)
    paste0(k$.pool, "|", unit_keys)
  })
  first_pos <- vapply(children$rows, `[`, integer(1), 1L)
  child_pool <- pool_of_row[first_pos]
  child_first_rows <- rows[first_pos]
  # Merged groups no longer line up with the keys built for grouping.
  child_keys <- if (length(unit_keys) == length(first_pos)) {
    unit_keys
  } else {
    digest_path_keys(frame, child_first_rows, child_vars)
  }
  N_vec <- tabulate(child_pool, nbins = length(new_keys))
  mos_all <- if (!is_null(mos)) frame[[mos]][child_first_rows]
  pool_children <- split(
    seq_along(child_pool),
    factor(
      child_pool,
      levels = seq_along(new_keys)
    )
  )

  resolved <- if (is_null(mos)) {
    # Without a size measure, a pool's `chance` depends on its size alone.
    sizes <- unique(N_vec)
    by_size <- lapply(sizes, function(N) {
      resolve_pool_chance(draw_spec, NULL, N)
    })
    by_size[match(N_vec, sizes)]
  } else {
    lapply(seq_along(new_keys), function(i) {
      resolve_pool_chance(draw_spec, mos_all[pool_children[[i]]], N_vec[i])
    })
  }
  n_target_vec <- vapply(resolved, function(r) r$n_target, numeric(1))
  reserve_vec <- if (!is_null(draw_spec$reserve)) {
    vapply(resolved, function(r) r$n_reserve %||% 0L, integer(1))
  }
  expected_vec <- vapply(resolved, function(r) sum(r$chance), numeric(1))
  chance <- unlist(lapply(resolved, `[[`, "chance"), use.names = FALSE)

  ids <- seq.int(next_unit, length.out = length(child_pool))
  new_units <- digest_unit_table(
    unit_id = ids,
    pool_id = next_pool + child_pool - 1L,
    counts = N_vec,
    chance = chance,
    is_certainty = unit_certainty_flags(
      stage$chance_kind,
      chance,
      draw_spec,
      lapply(resolved, `[[`, "certain"),
      N_vec
    ),
    n_descendants = lengths(children$rows)
  )
  new_reg <- setNames(ids, child_keys)

  stage$pools <- rbind(
    pools,
    make_pools(N_vec, n_target_vec, expected_vec, n_reserve = reserve_vec)
  )
  rownames(stage$pools) <- NULL
  stage$units <- rbind(units, new_units)
  rownames(stage$units) <- NULL
  stage$scope <- "universe"
  list(stage = stage, registry = c(registry, new_reg))
}

#' Signal a pool the design alone cannot resolve
#'
#' Callers catch the condition and stop with an error that names the stage.
#' @noRd
abort_unresolvable <- function(reason) {
  rlang::abort(reason, class = "samplyr_exante_unresolvable", call = NULL)
}

#' Whether one pool's `chance` values can be stored as a single constant
#'
#' Equal values are not enough under expected hits: a unit selected by the
#' certainty rule has its hits deterministically, which a constant cannot
#' record, so such a pool is stored by unit.
#' @noRd
digest_pool_is_constant <- function(chance_kind, chance, draw_spec, certain) {
  if (
    length(chance) > 1L && !anyNA(chance) && max(chance) - min(chance) >= 1e-12
  ) {
    return(FALSE)
  }
  if (identical(chance_kind, "inclusion_probability")) {
    return(TRUE)
  }
  flags <- unit_certainty_flags(
    chance_kind,
    chance,
    draw_spec,
    list(certain),
    length(chance)
  )
  !any(flags %in% TRUE)
}

#' Which units of a digest stage were selected with certainty
#'
#' An inclusion probability of one is certainty. An expected hit count of
#' one is not, so the certainty units of a stage drawn with replacement are
#' named: `certain` contains, pool by pool, the positions selected by a
#' declared rule. Without a rule such a stage has none to name, and the
#' flags stay missing.
#' @noRd
unit_certainty_flags <- function(
  chance_kind,
  chance,
  draw_spec,
  certain,
  counts
) {
  if (identical(chance_kind, "inclusion_probability")) {
    return(is_certainty_probability(chance))
  }
  if (!has_certainty_rule(draw_spec)) {
    return(rep(NA, length(chance)))
  }
  unlist(
    Map(
      function(idx, n) {
        flags <- logical(n)
        flags[idx] <- TRUE
        flags
      },
      certain,
      counts
    ),
    use.names = FALSE
  )
}

#' First-order values of one pool, from the design alone
#'
#' Mirrors the computation of `chance` in draw_sample() without drawing:
#' the selection algorithm changes which units are selected, never their
#' inclusion probabilities or expected hits. Stops with an error when the
#' value is not determined by (method, mos, n, frac).
#' @noRd
resolve_pool_chance <- function(
  draw_spec,
  mos_vals,
  N,
  forced_idx = NULL,
  zone = NULL
) {
  rlang::local_error_call(caller_env())
  if (identical(draw_spec$method_probabilities, "unknown")) {
    abort_unresolvable(paste0(
      "The registered method declares its selection probabilities ",
      "unknown, so they cannot be computed from the design."
    ))
  }
  method <- draw_spec$method
  wr <- is_multi_hit_method(draw_spec)
  random_size <- is_random_size_method(draw_spec)

  n <- draw_spec$n
  frac <- draw_spec$frac
  if (is_null(n) && !is_null(frac)) {
    n <- frac_pool_size(N, frac, draw_spec)
  }
  if (random_size && is.numeric(frac) && length(frac) == 1L) {
    frac <- frac_pool_rate(N, frac, draw_spec)
  }
  n_target <- if (
    random_size && !is.null(frac) && is.numeric(frac) && length(frac) == 1L
  ) {
    as.double(N * frac)
  } else if (!is.null(n)) {
    as.double(n)
  } else {
    NA_real_
  }
  # At a reserve stage the entire list is selected, its sample size plus the
  # reserve.
  n_reserve <- NULL
  if (!is_null(draw_spec$reserve) && !is_null(n)) {
    check_reserve_take(n, N)
    n_reserve <- as.integer(min(n + draw_spec$reserve, N) - min(n, N))
    n <- n + draw_spec$reserve
  }
  if (!wr && !is_null(n)) {
    n <- min(n, N)
  }

  base_chance <- function(mos_vals, n, N) {
    if (!is.na(mos_route(draw_spec))) {
      return(mos_chances(mos_vals, n, draw_spec, frac = frac)$pik)
    }
    if (identical(method, "bernoulli")) {
      rep(frac %||% (n / N), N)
    } else {
      rep(n / N, N)
    }
  }

  has_cert <- !is_null(draw_spec$certainty_size) ||
    !is_null(draw_spec$certainty_prop) ||
    !is_null(draw_spec$certainty_ids)
  if (!has_cert) {
    return(list(
      chance = base_chance(mos_vals, n, N),
      n_target = n_target,
      n_reserve = n_reserve
    ))
  }

  if (identical(method, "pps_poisson")) {
    n <- min(n_target, N)
    frac <- NULL
  }
  cert <- identify_certainty(
    mos_vals = mos_vals,
    n = n,
    certainty_size = draw_spec$certainty_size,
    certainty_prop = draw_spec$certainty_prop,
    forced_idx = forced_idx,
    take_all = pool_takes_all(draw_spec)
  )
  if (
    cert$n_remaining < 0 &&
      !identical(draw_spec$certainty_overflow, "allow")
  ) {
    abort_unresolvable(paste(
      "The number of certainty units exceeds the requested sample size.",
      "Execution also stops with an error, unless every unit of the pool",
      "is a certainty unit and certainty_overflow = \"allow\"."
    ))
  }
  chance <- numeric(N)
  chance[cert$certainty_idx] <- 1
  if (cert$n_remaining > 0 && length(cert$remaining_idx) > 0) {
    # Draws with replacement may outnumber the remaining units.
    n_prob <- if (wr) {
      cert$n_remaining
    } else {
      min(cert$n_remaining, length(cert$remaining_idx))
    }
    if (is_null(zone)) {
      chance[cert$remaining_idx] <- base_chance(
        mos_vals[cert$remaining_idx],
        n_prob,
        length(cert$remaining_idx)
      )
    } else {
      # A zoned remainder draws its fixed count from each zone.
      m <- draw_spec$certainty_plan$n_psu_per_zone
      for (rows in split(cert$remaining_idx, zone[cert$remaining_idx])) {
        chance[rows] <- base_chance(mos_vals[rows], m, length(rows))
      }
    }
  }
  # With replacement a `chance` of one is an expected hit, so the certainty
  # units are named rather than read from `chance`.
  list(chance = chance, n_target = n_target, certain = cert$certainty_idx)
}

#' Equal-count quantile bins of per-pool `chance` vectors
#'
#' Equal-count bins over the sorted `chance` vector, storing each bin's
#' mean and unit count. The n_units-weighted sum reproduces n_expected
#' exactly, unlike an interpolated quantile grid, which is not
#' mean-faithful under heavy skew. Pools with at most 101 units are
#' returned exact (one unit per bin).
#' @noRd
digest_quantile_bins <- function(chance_by_pool, pool_ids, pool_sizes) {
  n_pools <- length(chance_by_pool)
  if (
    !is.list(chance_by_pool) ||
      length(pool_ids) != n_pools ||
      length(pool_sizes) != n_pools
  ) {
    abort_internal(
      "Internal digest invariant failed: {.field chance} vectors, pool ids, and
       pool sizes must have equal lengths."
    )
  }
  if (
    !is_integerish_numeric(pool_sizes) ||
      any(pool_sizes < 0) ||
      any(pool_sizes > .Machine$integer.max)
  ) {
    abort_internal(
      "Internal digest invariant failed: pool sizes must be
       nonnegative integers."
    )
  }

  dist_list <- lapply(seq_along(chance_by_pool), function(i) {
    ch <- chance_by_pool[[i]]
    pool_size <- as.integer(pool_sizes[[i]])
    if (!length(ch) %in% c(1L, pool_size)) {
      abort_internal(
        "Internal digest invariant failed: pool {pool_ids[[i]]} has
         {length(ch)} stored {.field chance} values for declared size
         {pool_size}."
      )
    }
    if (pool_size == 0L) {
      return(list(
        pool_id = pool_ids[i][0],
        quantile = numeric(0),
        chance = numeric(0),
        n_units = integer(0)
      ))
    }
    if (length(ch) == 1L && pool_size > 1L) {
      return(list(
        pool_id = pool_ids[i],
        quantile = 0.5,
        chance = as.double(ch),
        n_units = pool_size
      ))
    }

    ch <- sort(ch)
    n <- pool_size
    k <- min(101L, n)
    ends <- as.integer(floor(n * seq_len(k) / k))
    starts <- c(1L, ends[-k] + 1L)
    list(
      pool_id = rep(pool_ids[i], k),
      quantile = ((starts + ends) / 2 - 0.5) / n,
      chance = if (k == n && length(ch) == n) {
        # A bin of one unit has its value as mean() returns it.
        as.double(ch) + 0
      } else {
        vapply(
          seq_len(k),
          function(j) mean(ch[starts[j]:ends[j]]),
          numeric(1)
        )
      },
      n_units = ends - starts + 1L
    )
  })
  # One table for all pools, not one per pool.
  column <- function(name) {
    vctrs::list_unchop(lapply(dist_list, `[[`, name))
  }
  data.frame(
    pool_id = column("pool_id"),
    quantile = column("quantile"),
    chance = column("chance"),
    n_units = column("n_units")
  )
}

#' Resolve a design's full ex-ante digest from a frame, without drawing
#'
#' Enumerates every pool of every stage over the universe frame and
#' resolves the inclusion probabilities or expected numbers of hits the
#' design would use, exactly as execution resolves them: parents split
#' before strata, stratum allocation replayed, these values computed with
#' the same formulas as the selection. Nothing is drawn and no random
#' numbers are consumed: every pool has `chance_status = "design_resolved"`,
#' `scope = "universe"` and `n_realized = 0`, with no selected trace.
#'
#' This is an extension API for packages that build on the digest
#' (such as samplens, which draws the ex-ante sampling card from it).
#' The list structure of the returned digest is internal and
#' versioned: it may change between samplyr releases, so extension
#' packages should pin a minimum samplyr version.
#'
#' `exante_digest()` stops with an error on a design whose pool structure
#' depends on the realization: a stage under a with-replacement parent (the
#' occurrence count of each parent is random) or under an element-level stage
#' (no unit registry to nest pools in).
#'
#' @param design A complete `sampling_design` (a `draw()` at every
#'   stage).
#' @param frame The sampling frame the design targets: one data frame for a
#'   shared hierarchy, or an ordered list of stage registers, as [execute()]
#'   takes them. Frames are read and checked with the same grammar
#'   `execute()` applies, so a frame this accepts is one execution accepts.
#' @param call Environment reported as the error call. By default an error
#'   names `exante_digest()`. A function that wraps it passes its own
#'   environment, so the error names that function instead.
#' @return An ex-ante frame digest list.
#' @family extension APIs
#' @seealso [get_frame_digest()], [frame_summary()]
#' @examples
#' design <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300)
#'
#' # Resolved from the frame alone: nothing is drawn, no seed is consumed
#' digest <- exante_digest(design, bfa_eas)
#' digest$status
#' digest$stages[[1]]$scope
#' @export
exante_digest <- function(design, frame, call = rlang::current_env()) {
  as_printed_digest(resolve_exante_digest(design, frame, call = call))
}

#' Apply execution's checks of stage frame values to an ex-ante walk
#'
#' A frame that `execute()` rejects, for a missing stratum or MOS value or a
#' PRN out of range, has no probabilities to resolve. Each stage's effective
#' frame is checked in full, since the inclusion probability or expected hits
#' of every unit are required. An empty
#' frame is left to the walk.
#' @noRd
check_exante_stage_frames <- function(
  design,
  frames_by_stage,
  call = caller_env()
) {
  for (i in seq_along(frames_by_stage)) {
    frame <- frames_by_stage[[i]]
    if (!is_null(frame) && nrow(frame) > 0L) {
      validate_frame_vars(
        frame,
        design$stages[[i]],
        parent_cluster_vars = collect_ancestor_cluster_vars(design, i),
        call = call
      )
    }
  }
  invisible(NULL)
}

#' The ex-ante digest of a design's first stages
#'
#' The inclusion probabilities or expected hits of a stage depend on the
#' stages above it, so what can be resolved
#' alone is a prefix. `depth` is its length, `NULL` for every stage. The
#' frame then needs only the variables of those stages, as `execute()` with
#' `stages` does.
#' @noRd
resolve_exante_digest <- function(
  design,
  frame,
  depth = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  stages_spec <- design$stages
  incomplete <- length(stages_spec) == 0 ||
    any(vapply(
      stages_spec,
      function(s) is_null(s$draw_spec),
      logical(1)
    ))
  if (incomplete) {
    abort_samplyr(
      c(
        "The design has no complete {.fn draw} specification.",
        "i" = "A preview computes the first-order values from the design,
               so every stage requires a {.fn draw}."
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  # Reuse execution frame rules for the ex-ante walk.
  supplied <- normalize_frame_input(frame, call = call)
  # Apply the shared executable-frame checks.
  check_frames_executable(
    supplied$frames,
    labels = supplied$labels,
    allow_generated = FALSE,
    allow_stripped = FALSE,
    require_rows = FALSE,
    call = call
  )
  prefix <- seq_len(depth %||% length(stages_spec))
  scheduled <- exante_schedule(
    design,
    supplied$frames,
    if (is_null(depth)) NULL else prefix,
    call = call
  )
  schedule <- scheduled$schedule
  design <- scheduled$design
  # The fingerprint below reads the frames as supplied.
  effective <- exante_stage_frames(
    design,
    schedule,
    supplied$frames[[1L]],
    length(prefix),
    call = call
  )
  schedule <- effective$schedule
  stage_frames <- effective$stage_frames
  effective_frames_by_stage <- effective$by_stage
  frame_index_by_stage <- effective$frame_index
  # A size for a stratum no unit can reach is rejected, as in execute(). An
  # empty register has no pools, so the strata named by a size are not read.
  if (nrow(stage_frames[[1L]]) > 0L) {
    check_schedule_strata_known(schedule, stage_frames, design, call = call)
  }
  # A reserve pool of sample size below 2 is rejected by name, as in execute().
  for (stage in seq_along(effective_frames_by_stage)) {
    if (!is_null(design$stages[[stage]]$draw_spec$reserve)) {
      targets <- check_stage_targets(
        design,
        stage,
        effective_frames_by_stage[[stage]]
      )
      refuse_reserve_take(stage, targets$thin_reserve, call = call)
    }
  }

  validate_certainty_bridge(design, schedule, call = call)
  # Fingerprint supplied rather than inherited columns.
  input_frames_by_stage <- supplied$frames[frame_index_by_stage]

  # Record the supplied frame used by each stage.
  frames_reg <- build_digest_frames(design, input_frames_by_stage)

  stages_out <- vector("list", length(prefix))
  pool_keys <- vector("list", length(prefix))
  pool_labels <- vector("list", length(prefix))
  pool_moved <- vector("list", length(prefix))
  pool_tied <- vector("list", length(prefix))
  pool_certain <- vector("list", length(prefix))
  registry <- NULL
  for (stage_idx in prefix) {
    if (stage_idx > 1L) {
      prev <- stages_spec[[stage_idx - 1L]]
      # Shared scheduling rejects unlinked intermediate element stages.
      if (is_multi_hit_method(prev$draw_spec)) {
        abort_samplyr(
          c(
            "Stage {stage_idx} can be resolved before the draw only when
             stage {stage_idx - 1L} is drawn without replacement.",
            "x" = "Stage {stage_idx - 1L} is drawn with replacement or with
                   minimum replacement, so the number of hits of each parent
                   unit is random.",
            "i" = "For the expected number of hits of each unit, use
                   {.code exante_expectation(design, frame, key = )}."
          ),
          class = "samplyr_error_exante_unsupported",
          call = call
        )
      }
    }
    built <- with_exante_stage_errors(
      build_exante_stage(
        design,
        stage_idx,
        effective_frames_by_stage[[stage_idx]],
        registry,
        frame_ref = frames_reg$ref[[stage_idx]]
      ),
      stage_idx,
      call = call
    )
    stages_out[[stage_idx]] <- built$stage
    registry <- built$registry
    pool_keys[[stage_idx]] <- built$pool_keys
    pool_labels[[stage_idx]] <- built$pool_labels
    pool_moved[[stage_idx]] <- built$pool_moved
    pool_tied[[stage_idx]] <- built$pool_tied
    pool_certain[[stage_idx]] <- built$pool_certain
  }

  digest <- new_frame_digest(
    frames = frames_reg$records,
    stages = stages_out,
    privacy = digest_privacy(mode = "summary"),
    status = "complete"
  )
  validate_frame_digest(digest)
  # Keep ex-ante parent ancestry as an internal attribute.
  attr(digest, "exante_pool_keys") <- pool_keys
  attr(digest, "exante_pool_labels") <- pool_labels
  attr(digest, "exante_pool_moved") <- pool_moved
  attr(digest, "exante_pool_tied") <- pool_tied
  attr(digest, "exante_pool_certain") <- pool_certain
  digest
}

#' Every pool of one ex-ante stage, with the exact first-order value of each
#' unit
#'
#' Split out of `build_exante_stage()` so the resolution has one
#' implementation. The digest summarizes what this returns, sometimes into
#' quantile bins, whereas `exante_expectation()` keeps the vector. A
#' second copy of the pool construction and the allocation would drift from
#' the first.
#'
#' Each pool also has the frame rows of its units and, for each of those
#' rows, the unit it belongs to. At a clustered stage one value is resolved
#' per cluster, and every row of that cluster has it.
#' @noRd
resolve_exante_pools <- function(design, stage_idx, frame, parent_registry) {
  rlang::local_error_call(caller_env())
  spec <- design$stages[[stage_idx]]
  draw_spec <- spec$draw_spec
  strata_spec <- spec$strata
  strata_vars <- strata_spec$vars
  cluster_vars <- spec$clusters$vars
  is_cluster <- !is_null(cluster_vars)
  ancestor_vars <- collect_ancestor_cluster_vars(design, stage_idx)
  wr <- is_multi_hit_method(draw_spec)

  if (
    is_null(strata_vars) &&
      is_null(draw_spec$n) &&
      is_null(draw_spec$frac) &&
      !identical(draw_spec$certainty_plan$role, "take")
  ) {
    abort_internal(
      "Cannot determine sample size"
    )
  }

  if (is_cluster) {
    check_exante_cluster_invariants(
      frame,
      draw_spec,
      strata_vars,
      ancestor_vars,
      cluster_vars
    )
  }

  if (nrow(frame) == 0L) {
    # An empty register has no pool at any stage.
    parent_groups <- list()
    parent_ids <- integer(0)
  } else if (stage_idx == 1L) {
    parent_groups <- list(seq_len(nrow(frame)))
    parent_ids <- NA_integer_
  } else {
    keys_all <- digest_path_keys(
      frame,
      seq_len(nrow(frame)),
      ancestor_vars
    )
    parent_all <- unname(parent_registry[keys_all])
    parent_groups <- split(seq_len(nrow(frame)), parent_all)
    parent_ids <- as.integer(names(parent_groups))
  }

  pool_label <- function(first_row) {
    exante_pool_labels(
      design,
      stage_idx,
      frame,
      first_row,
      strata_vars,
      ancestor_vars
    )
  }
  pools_acc <- list()
  add_pool <- function(
    parent,
    urows,
    pool_spec,
    n_desc,
    keys,
    rows = urows,
    row_units = seq_along(urows),
    moved = NA_real_,
    tied = NA
  ) {
    rlang::local_error_call(caller_env())
    mos_vals <- if (!is_null(draw_spec$mos)) {
      frame[[draw_spec$mos]][urows]
    }
    pool <- certainty_pool_rows(pool_spec, frame[urows, , drop = FALSE])
    resolved <- tryCatch(
      resolve_pool_chance(
        pool_spec,
        mos_vals,
        length(urows),
        pool$forced_idx,
        pool$zone
      ),
      samplyr_error_mos_zero_sum = function(e) {
        abort_exante_mos_pool(e, stage_idx, pool_label(urows[1]))
      },
      samplyr_error_mos_too_few_positive = function(e) {
        abort_exante_mos_pool(e, stage_idx, pool_label(urows[1]))
      },
      samplyr_error_certainty_zero_probability = function(e) {
        stop_in_pool(e, stage_idx, pool_label(urows[1]))
      }
    )
    pools_acc[[length(pools_acc) + 1L]] <<- list(
      parent = parent,
      first_row = urows[1],
      N = length(urows),
      n_target = resolved$n_target,
      n_reserve = resolved$n_reserve,
      chance = resolved$chance,
      certain = resolved$certain,
      n_desc = n_desc,
      keys = keys,
      rows = rows,
      row_units = row_units,
      moved = moved,
      tied = tied
    )
  }

  read_parent <- if (stage_idx > 1L) {
    parent_table_reader(draw_spec, strata_spec, frame, ancestor_vars)
  }
  for (g in seq_along(parent_groups)) {
    rows <- parent_groups[[g]]
    stage_spec <- list(draw = draw_spec, strata = strata_spec)
    if (!is_null(read_parent)) {
      # The rows of the stage's tables that can name this parent.
      stage_spec <- read_parent(frame[rows, , drop = FALSE])
    }
    parent_draw <- resolve_parent_draw_spec(
      stage_spec$draw,
      frame[rows, , drop = FALSE]
    )
    if (is_cluster) {
      ckeys <- digest_path_keys(
        frame,
        rows,
        c(ancestor_vars, cluster_vars)
      )
      first_of <- !duplicated(ckeys)
      unit_rows <- rows[first_of]
      n_desc <- as.integer(
        table(factor(ckeys, levels = ckeys[first_of]))
      )
      unit_keys <- ckeys[first_of]
    } else {
      unit_rows <- rows
      n_desc <- NULL
      unit_keys <- NULL
    }

    if (is_null(strata_vars)) {
      add_pool(
        parent_ids[g],
        unit_rows,
        parent_draw,
        n_desc,
        unit_keys,
        rows = rows,
        row_units = if (is_cluster) match(ckeys, unit_keys) else seq_along(rows)
      )
      next
    }

    skeys <- digest_path_keys(frame, unit_rows, strata_vars)
    sgroups <- split(
      seq_along(unit_rows),
      factor(skeys, levels = unique(skeys))
    )
    info <- stratum_info_from_groups(
      frame,
      strata_vars,
      lapply(sgroups, function(ix) unit_rows[ix])
    )
    info <- calculate_stratum_sizes(info, stage_spec$strata, parent_draw)
    info_keys <- make_group_key(info, strata_vars)
    # A label names a stratum among this parent's, as read in the draw.
    lookup <- prepare_stratum_draw_lookup(
      parent_draw,
      strata_vars,
      frame[unit_rows, strata_vars, drop = FALSE]
    )
    # Attribute a parent's redistribution to its first pool.
    parent_moved <- attr(info, "n_moved")
    if (is_cluster) {
      # Each row's pool, through the cluster it belongs to.
      unit_pool <- rep(NA_integer_, length(unit_rows))
      unit_pool[unlist(sgroups)] <- rep(seq_along(sgroups), lengths(sgroups))
      rows_by_pool <- split(
        seq_along(rows),
        factor(unit_pool[match(ckeys, unit_keys)], levels = seq_along(sgroups))
      )
    }

    for (s in seq_along(sgroups)) {
      urows <- unit_rows[sgroups[[s]]]
      key_row <- frame[urows[1], strata_vars, drop = FALSE]
      skey <- make_group_key(key_row, strata_vars)
      pool_spec <- resolve_stratum_draw_spec(
        parent_draw,
        keys = key_row,
        strata_vars = strata_vars,
        stratum_key = skey,
        lookup = lookup
      )
      # Match draw-time precedence for allocated counts and fractions.
      pool_spec$n <- as.double(info$.n_h[match(skey, info_keys)])
      pool_keys <- if (is_null(unit_keys)) NULL else unit_keys[sgroups[[s]]]
      pool_rows <- if (is_cluster) rows[rows_by_pool[[s]]] else urows
      add_pool(
        parent_ids[g],
        urows,
        pool_spec,
        if (is_null(n_desc)) NULL else n_desc[sgroups[[s]]],
        pool_keys,
        rows = pool_rows,
        row_units = if (is_cluster) {
          match(ckeys[rows_by_pool[[s]]], pool_keys)
        } else {
          seq_along(pool_rows)
        },
        moved = if (s == 1L) parent_moved else parent_moved * 0,
        tied = attr(info, "tied")[match(skey, info_keys)]
      )
    }
  }

  list(
    pools = pools_acc,
    draw_spec = draw_spec,
    strata_vars = strata_vars,
    ancestor_vars = ancestor_vars,
    is_cluster = is_cluster,
    wr = wr
  )
}

#' One ex-ante stage record: every pool enumerated, first-order values
#' resolved
#' @noRd
build_exante_stage <- function(
  design,
  stage_idx,
  frame,
  parent_registry,
  frame_ref = 1L
) {
  rlang::local_error_call(caller_env())
  resolved <- resolve_exante_pools(
    design,
    stage_idx,
    frame,
    parent_registry
  )
  pools_acc <- resolved$pools
  draw_spec <- resolved$draw_spec
  strata_vars <- resolved$strata_vars
  ancestor_vars <- resolved$ancestor_vars
  is_cluster <- resolved$is_cluster
  wr <- resolved$wr

  n_pools <- length(pools_acc)
  first_rows <- vapply(pools_acc, function(p) p$first_row, integer(1))
  chance_by_pool <- lapply(pools_acc, function(p) p$chance)

  pools <- digest_pool_table(
    pool_id = seq_len(n_pools),
    parent_unit = vapply(
      pools_acc,
      function(p) as.integer(p$parent),
      integer(1)
    ),
    frame = frame,
    first_rows = first_rows,
    strata_vars = strata_vars,
    N = vapply(pools_acc, function(p) as.integer(p$N), integer(1)),
    n_target = vapply(
      pools_acc,
      function(p) as.double(p$n_target),
      numeric(1)
    ),
    n_reserve = if (!is_null(draw_spec$reserve)) {
      vapply(
        pools_acc,
        function(p) as.integer(p$n_reserve %||% 0L),
        integer(1)
      )
    },
    n_expected = vapply(chance_by_pool, sum, numeric(1)),
    n_realized = 0L,
    scope = "universe",
    chance_status = "design_resolved"
  )

  chance_kind <- if (wr) "expected_hits" else "inclusion_probability"
  is_const <- vapply(
    pools_acc,
    function(p) {
      digest_pool_is_constant(chance_kind, p$chance, draw_spec, p$certain)
    },
    logical(1)
  )
  storage <- if (is_cluster) {
    "units"
  } else if (all(is_const)) {
    "constant"
  } else {
    "quantiles"
  }

  units <- NULL
  registry <- NULL
  chance_distribution <- NULL
  if (identical(storage, "constant")) {
    pools$chance <- vapply(
      chance_by_pool,
      function(ch) {
        if (length(ch) == 0) 0 else ch[1]
      },
      numeric(1)
    )
  } else if (identical(storage, "quantiles")) {
    chance_distribution <- digest_quantile_bins(
      chance_by_pool = chance_by_pool,
      pool_ids = pools$pool_id,
      pool_sizes = pools$N
    )
  } else {
    counts <- pools$N
    chance_all <- as.numeric(unlist(chance_by_pool, use.names = FALSE))
    units <- digest_unit_table(
      unit_id = seq_len(sum(counts)),
      pool_id = rep.int(pools$pool_id, counts),
      counts = counts,
      chance = chance_all,
      is_certainty = unit_certainty_flags(
        chance_kind,
        chance_all,
        draw_spec,
        lapply(pools_acc, `[[`, "certain"),
        counts
      ),
      n_descendants = as.integer(unlist(
        lapply(pools_acc, function(p) p$n_desc),
        use.names = FALSE
      ))
    )
    registry <- setNames(
      units$unit_id,
      unlist(lapply(pools_acc, function(p) p$keys), use.names = FALSE)
    )
  }

  stage <- new_digest_stage(
    stage_id = stage_idx,
    frame_ref = as.integer(frame_ref),
    unit_level = if (is_cluster) "cluster" else "element",
    scope = "universe",
    chance_kind = chance_kind,
    probabilities = draw_spec$method_probabilities,
    order_kind = "input",
    storage = storage,
    pools = pools,
    units = units,
    chance_distribution = chance_distribution,
    selected = NULL,
    strata = strata_vars
  )
  pool_parent_key <- if (stage_idx == 1L) {
    rep("", n_pools)
  } else {
    digest_path_keys(frame, first_rows, ancestor_vars)
  }
  list(
    stage = stage,
    registry = registry,
    pool_keys = pool_parent_key,
    pool_labels = exante_pool_labels(
      design,
      stage_idx,
      frame,
      first_rows,
      strata_vars,
      ancestor_vars
    ),
    pool_moved = vapply(pools_acc, function(p) as.double(p$moved), numeric(1)),
    pool_tied = vapply(pools_acc, function(p) as.logical(p$tied), logical(1)),
    pool_certain = if (wr && has_certainty_rule(draw_spec)) {
      vapply(pools_acc, function(p) length(p$certain), integer(1))
    } else if (wr) {
      rep(NA_integer_, length(pools_acc))
    } else {
      vapply(
        chance_by_pool,
        function(ch) sum(is_certainty_probability(ch)),
        integer(1)
      )
    }
  )
}

#' Stop with an error for a pool the ex-ante walk cannot draw from by size
#'
#' The error names the pool. The class of `cnd` is kept, as `execute()` and
#' `validate_frame()` reject the same pool, so a caller handles one
#' condition regardless of the route.
#' @noRd
abort_exante_mos_pool <- function(cnd, stage_idx, label) {
  zero <- inherits(cnd, "samplyr_error_mos_zero_sum")
  abort_samplyr(
    c(
      if (zero) {
        "Stage {stage_idx}: no unit with a positive measure of size is left
         to draw in a pool."
      } else {
        "Stage {stage_idx}: the sample size exceeds the number of units with a
         positive measure of size in a pool."
      },
      if (!is.na(label)) c("i" = "Pool: {.val {label}}."),
      "i" = "{.fn validate_frame} names every such pool."
    ),
    class = if (zero) {
      "samplyr_error_mos_zero_sum"
    } else {
      "samplyr_error_mos_too_few_positive"
    },
    stage = stage_idx,
    call = NULL
  )
}

#' Re-raise an error with the stratum or pool it arose in
#' @noRd
stop_in_pool <- function(cnd, stage_idx, label) {
  if (!is.na(label)) {
    noun <- if (stage_idx == 1L) "stratum" else "pool"
    cnd$body <- c(cnd$body, i = cli::format_inline("In {noun} {.val {label}}"))
  }
  stop(cnd)
}

#' Each ex-ante pool as execution names it in a condition's `pool_keys`
#'
#' The parent path in the user's values, then the stratum, leaving out
#' stratum variables that repeat the parent. A stage-1 pool without strata
#' has nothing to name and reads `NA`.
#' @noRd
exante_pool_labels <- function(
  design,
  stage_idx,
  frame,
  first_rows,
  strata_vars,
  ancestor_vars
) {
  label_vars <- setdiff(strata_vars %||% character(0), ancestor_vars)
  stratum <- key_labels(frame[first_rows, label_vars, drop = FALSE], label_vars)
  if (stage_idx == 1L) {
    return(ifelse(nzchar(stratum), stratum, NA_character_))
  }
  parent <- path_labels(
    frame[first_rows, ancestor_vars, drop = FALSE],
    ancestor_vars,
    ancestor_cluster_levels(design, stage_idx)
  )
  ifelse(nzchar(stratum), paste(parent, stratum, sep = " > "), parent)
}

#' Ex-ante mirror of the per-cluster invariance check of
#' sample_clusters(): the resolved values are read once per cluster, which
#' is valid only when the frame has one value per cluster.
#' @noRd
check_exante_cluster_invariants <- function(
  frame,
  draw_spec,
  strata_vars,
  ancestor_vars,
  cluster_vars
) {
  invariant_vars <- cluster_invariant_vars(frame, draw_spec, strata_vars)
  if (length(invariant_vars) == 0) {
    return(invisible(NULL))
  }
  frame <- invariant_frame(frame, draw_spec, strata_vars)
  key_vars <- unique(c(ancestor_vars, cluster_vars))
  for (v in unique(c(key_vars, invariant_vars))) {
    check_key_precision(frame[[v]], v)
  }
  n_clusters <- vctrs::vec_unique_count(frame[, key_vars, drop = FALSE])
  if (
    vctrs::vec_unique_count(
      frame[, unique(c(key_vars, invariant_vars)), drop = FALSE]
    ) ==
      n_clusters
  ) {
    return(invisible(NULL))
  }
  varying <- invariant_vars[vapply(
    invariant_vars,
    function(v) {
      vctrs::vec_unique_count(frame[, c(key_vars, v), drop = FALSE]) !=
        n_clusters
    },
    logical(1)
  )]
  if (length(varying) > 0) {
    abort_cluster_invariants(varying, cluster_vars)
  }
  invisible(NULL)
}

#' Structure of a stage manifest that replicates must share
#' @noRd
digest_stage_structure <- function(stage) {
  pools <- stage$pools
  list(
    pools = pools[setdiff(names(pools), "n_realized")],
    units = stage$units
  )
}

#' Narrow the stages required to build later replicates
#'
#' merge_replicated_digests() keeps the stages before the first one whose
#' structure differs between two replicates. Equality is transitive, so
#' comparing each replicate with the first one that reached a stage finds
#' that difference, and later replicates can stop building there. The
#' depth never drops below one stage.
#' @noRd
update_digest_prefix <- function(tracker, digest) {
  if (is_null(digest)) {
    return(tracker)
  }
  for (k in seq_len(min(length(digest$stages), tracker$depth))) {
    stage <- digest$stages[[k]]
    key <- as.character(stage$stage_id)
    structure <- digest_stage_structure(stage)
    if (is_null(tracker$seen[[key]])) {
      tracker$seen[[key]] <- structure
    } else if (!identical(tracker$seen[[key]], structure)) {
      tracker$depth <- max(k - 1L, 1L)
      break
    }
  }
  tracker
}

#' Merge per-replicate digests into one manifest
#'
#' Population structure is shared across replicates only where it is
#' actually the same object: stage-1 pools are deterministic given the
#' frame and design, but later-stage pools hang off the replicate's
#' realized parents and can differ between replicates. The merge keeps
#' the deepest stage prefix whose structure is identical across all
#' replicates that reached it, stacks per-replicate selected traces
#' with a replicate column, keeps n_realized when it is identical
#' across replicates, and marks the digest "partial" when
#' replicate-specific later stages had to be dropped.
#' @noRd
merge_replicated_digests <- function(digests) {
  if (
    length(digests) == 0 ||
      any(vapply(digests, is_null, logical(1)))
  ) {
    return(NULL)
  }
  # A shortened build records how many stages it reached.
  n_stages <- vapply(
    digests,
    function(d) attr(d, "reached_stages") %||% length(d$stages),
    integer(1)
  )
  base <- digests[[which.max(n_stages)]]
  base_reached <- max(n_stages)
  attr(base, "reached_stages") <- NULL

  keep <- length(base$stages)
  for (k in seq_along(base$stages)) {
    if (k > keep) {
      break
    }
    sid <- base$stages[[k]]$stage_id
    sel_parts <- list()
    realized_list <- vector("list", length(digests))
    present_in_all <- TRUE
    shared <- TRUE
    for (r in seq_along(digests)) {
      ids_r <- vapply(
        digests[[r]]$stages,
        function(s) s$stage_id,
        integer(1)
      )
      pos <- match(sid, ids_r)
      if (is.na(pos)) {
        present_in_all <- FALSE
        next
      }
      st <- digests[[r]]$stages[[pos]]
      if (
        !identical(
          digest_stage_structure(st),
          digest_stage_structure(base$stages[[k]])
        )
      ) {
        shared <- FALSE
        break
      }
      realized_list[[r]] <- st$pools$n_realized
      sel <- st$selected
      if (!is_null(sel) && nrow(sel) > 0) {
        sel$replicate <- r
        sel_parts[[length(sel_parts) + 1L]] <- sel
      }
    }
    if (!shared) {
      keep <- k - 1L
      break
    }
    merged_sel <- NULL
    if (length(sel_parts) > 0) {
      merged_sel <- vctrs::vec_rbind(!!!sel_parts)
    }
    base$stages[[k]]$selected <- merged_sel

    seen <- realized_list[!vapply(realized_list, is_null, logical(1))]
    constant <- present_in_all &&
      length(seen) > 0 &&
      all(vapply(seen, identical, logical(1), y = seen[[1]]))
    if (!constant) {
      base$stages[[k]]$pools$n_realized <- NA_integer_
    }
  }

  if (keep == 0L) {
    return(NULL)
  }
  if (keep < base_reached) {
    base$stages <- base$stages[seq_len(keep)]
    base$status <- "partial"
  }
  base$version <- digest_schema_version(base$stages)
  validate_frame_digest(base)
  base
}

#' Append continuation stages to a prior digest
#'
#' The prior manifest is immutable. The continuation appends new frame
#' records (content-deduplicated against the prior registry) and new
#' stage manifests. Pools of the first new stage link to the prior
#' last stage's units through the ancestry keys stored with its
#' selected trace.
#' @param sample The continued sample's rows, to attach the `sample_row`
#'   locator to the last stage's trace, or `NULL` for none.
#' @noRd
merge_continuation_digest <- function(
  prior,
  design,
  stage_ids,
  stage_traces,
  stage_frames,
  input_frames,
  sample = NULL
) {
  reached <- which(!vapply(stage_traces, is_null, logical(1)))
  stage_ids <- stage_ids[reached]
  stage_traces <- stage_traces[reached]
  stage_frames <- stage_frames[reached]
  input_frames <- input_frames[reached]
  if (length(stage_ids) == 0) {
    return(prior)
  }
  mode <- prior$privacy$mode

  new_reg <- build_digest_frames(design, input_frames)
  prior_hashes <- vapply(
    prior$frames,
    function(f) f$fingerprint_exact %||% NA_character_,
    character(1)
  )
  next_id <- max(vapply(
    prior$frames,
    function(f) f$frame_id,
    integer(1)
  ))
  kept <- list()
  id_map <- integer(length(new_reg$records))
  for (j in seq_along(new_reg$records)) {
    rec <- new_reg$records[[j]]
    existing <- match(rec$fingerprint_exact, prior_hashes)
    if (!is.na(existing)) {
      id_map[j] <- prior$frames[[existing]]$frame_id
    } else {
      next_id <- next_id + 1L
      rec$frame_id <- next_id
      # Continuation frames contain realized parents only.
      rec$scope <- "eligible"
      kept[[length(kept) + 1L]] <- rec
      id_map[j] <- next_id
    }
  }
  frame_refs <- id_map[new_reg$ref]

  last <- prior$stages[[length(prior$stages)]]
  registry <- NULL
  if (
    identical(last$storage, "units") &&
      !is_null(last$selected) &&
      "key" %in% names(last$selected)
  ) {
    registry <- setNames(
      as.integer(last$selected$unit_id),
      last$selected$key
    )
  }

  new_stages <- vector("list", length(stage_ids))
  for (i in seq_along(stage_ids)) {
    built <- build_digest_stage(
      design = design,
      stage_idx = stage_ids[i],
      pos = length(prior$stages) + i,
      trace = stage_traces[[i]],
      frame = stage_frames[[i]],
      frame_ref = frame_refs[i],
      parent_registry = registry,
      mode = mode
    )
    new_stages[[i]] <- built$stage
    registry <- built$registry
  }

  # As a one-call execution does, link the last stage's trace to the rows.
  if (!is_null(sample)) {
    new_stages[[length(new_stages)]] <- attach_sample_rows(
      c(prior$stages, new_stages),
      design,
      sample
    )
  }

  digest <- prior
  digest$frames <- c(prior$frames, kept)
  digest$stages <- c(prior$stages, new_stages)
  digest$version <- digest_schema_version(digest$stages)
  validate_frame_digest(digest)
  digest
}

#' Merge the digests of the occasions drawn one at a time
#'
#' Each occasion extended the master's digest with its own later stages, and
#' `parts` contains what each added: its new frame records and stage records.
#' The merge keeps one record per later stage, with every occasion's pools,
#' units and selected trace in the order of their parent units, so it does
#' not depend on the order the occasions were drawn in. A listing passed for
#' every occasion keeps its frame record. Distinct listings give one record of
#' the rows from which the occasions were drawn, without a fingerprint, since
#' no single frame contains them.
#' @noRd
merge_occasion_draw_digests <- function(prior, parts) {
  n_new <- unique(vapply(parts, function(p) length(p$stages), integer(1)))
  if (length(n_new) != 1L || n_new == 0L) {
    abort_internal(
      "The occasions did not record the same stages."
    )
  }
  prior_ids <- vapply(prior$frames, function(f) f$frame_id, integer(1))
  find_record <- function(part, ref) {
    pool <- if (ref %in% prior_ids) prior$frames else part$frames
    pool[[match(ref, vapply(pool, function(f) f$frame_id, integer(1)))]]
  }

  frames <- prior$frames
  next_id <- max(prior_ids)
  record_ids <- list()
  unit_maps <- NULL
  stages <- vector("list", n_new)
  for (i in seq_len(n_new)) {
    per_occasion <- lapply(parts, function(p) p$stages[[i]])
    refs <- vapply(per_occasion, function(s) s$frame_ref, integer(1))
    key <- paste(refs, collapse = " ")
    if (is_null(record_ids[[key]])) {
      recs <- Map(find_record, parts, refs)
      exact <- vapply(
        recs,
        function(f) f$fingerprint_exact %||% NA_character_,
        ""
      )
      if (!anyNA(exact) && all(exact == exact[1]) && refs[1] %in% prior_ids) {
        record_ids[[key]] <- refs[1]
      } else {
        next_id <- next_id + 1L
        rec <- recs[[1]]
        if (anyNA(exact) || any(exact != exact[1])) {
          rows <- Map(
            function(p, ref) {
              first <- p$stages[[match(
                ref,
                vapply(
                  p$stages,
                  function(s) s$frame_ref,
                  integer(1)
                )
              )]]
              digest_stage_frame_rows(first)
            },
            parts,
            refs
          )
          rec <- new_digest_frame(
            frame_id = next_id,
            n_rows = sum(unlist(rows)),
            roles = rec$roles,
            scope = "eligible"
          )
        }
        rec$frame_id <- next_id
        frames <- c(frames, list(rec))
        record_ids[[key]] <- next_id
      }
    }
    merged <- merge_occasion_stage(per_occasion, unit_maps)
    merged$stage$frame_ref <- as.integer(record_ids[[key]])
    stages[[i]] <- merged$stage
    unit_maps <- merged$unit_maps
  }

  digest <- prior
  digest$frames <- frames
  digest$stages <- c(prior$stages, stages)
  digest$version <- digest_schema_version(digest$stages)
  validate_frame_digest(digest)
  digest
}

#' The frame rows of a stage record
#' @noRd
digest_stage_frame_rows <- function(stage) {
  if (
    identical(stage$unit_level, "cluster") &&
      !is_null(stage$units$n_descendants)
  ) {
    return(sum(stage$units$n_descendants))
  }
  sum(stage$pools$N)
}

#' One stage record from the same stage of several occasions
#'
#' `unit_maps` renumbers the parent units of the previous stage, occasion by
#' occasion, and the result contains the map of this stage for the next one.
#' @noRd
merge_occasion_stage <- function(per_occasion, unit_maps) {
  base <- per_occasion[[1]]
  fields <- c(
    "stage_id",
    "unit_level",
    "scope",
    "chance_kind",
    "probabilities",
    "order_kind",
    "storage",
    "strata"
  )
  for (s in per_occasion[-1]) {
    if (!identical(s[fields], base[fields])) {
      abort_internal(
        "Stage {base$stage_id} was recorded differently in different occasions."
      )
    }
  }
  if (
    any(vapply(
      per_occasion,
      function(s) !is_null(s$diagnostics$spatial),
      logical(1)
    ))
  ) {
    abort_internal(
      "The spatial diagnostics of separate occasions do not combine."
    )
  }

  pools <- vctrs::vec_rbind(
    !!!lapply(seq_along(per_occasion), function(w) {
      p <- per_occasion[[w]]$pools
      if (!is_null(unit_maps)) {
        p$parent_unit <- unit_maps[[w]][p$parent_unit]
      }
      p$.occasion <- w
      p
    })
  )
  ord <- order(
    pools$parent_unit,
    pools$parent_occurrence %||% integer(nrow(pools)),
    pools$.occasion,
    pools$pool_id
  )
  pools <- pools[ord, , drop = FALSE]
  pool_maps <- lapply(seq_along(per_occasion), function(w) {
    map <- integer(max(per_occasion[[w]]$pools$pool_id))
    here <- pools$.occasion == w
    map[pools$pool_id[here]] <- which(here)
    map
  })
  pools$pool_id <- seq_len(nrow(pools))
  pools$.occasion <- NULL
  rownames(pools) <- NULL

  tables <- function(field) lapply(per_occasion, `[[`, field)

  new_units <- NULL
  units <- NULL
  if (identical(base$storage, "units")) {
    units <- stack_occasion_tables(
      lapply(seq_along(per_occasion), function(w) {
        u <- per_occasion[[w]]$units
        u$.occasion <- rep(w, nrow(u))
        u$.old <- u$unit_id
        u
      }),
      pool_maps
    )
    units$unit_id <- seq_len(nrow(units))
    new_units <- lapply(seq_along(per_occasion), function(w) {
      here <- units$.occasion == w
      map <- integer(max(c(0L, units$.old[here])))
      map[units$.old[here]] <- units$unit_id[here]
      map
    })
    units$.occasion <- units$.old <- NULL
  }

  diagnostics <- NULL
  for (name in c("balance", "bounds")) {
    tab <- stack_occasion_tables(
      lapply(per_occasion, function(s) s$diagnostics[[name]]),
      pool_maps
    )
    if (!is_null(tab)) {
      diagnostics[[name]] <- tab
    }
  }

  stage <- base
  stage$pools <- pools
  stage$units <- units
  stage$chance_distribution <- stack_occasion_tables(
    tables("chance_distribution"),
    pool_maps
  )
  stage$selected <- stack_occasion_tables(
    tables("selected"),
    pool_maps,
    new_units
  )
  stage$diagnostics <- diagnostics
  list(stage = stage, unit_maps = new_units)
}

#' The digest of the rows of an occasion, from a master drawn occasion by
#' occasion
#'
#' A complete master is the occasion's entire first phase, so its digest is the
#' occasion's. Otherwise each draw's later-stage records are cut to the pools
#' that contain the rows, matched by their digest keys, and merged onto the
#' master's. `NULL` when a record is missing or the keys do not match.
#' @noRd
occasion_rows_digest <- function(master, rows) {
  draws <- attr(master, "metadata")$per_occasion_draws %||% list()
  if (length(draws) == 0L || length(remaining_stages(master)) == 0L) {
    return(occasion_master_digest(master))
  }
  prior <- master_executed_digest(master)
  if (is_null(prior)) {
    return(NULL)
  }
  record <- sample_panel_record(master)
  design <- draws[[1L]]$design
  parts <- list()
  for (d in draws) {
    if (is_null(d$frame_digest)) {
      return(NULL)
    }
    part <- filter_draw_digest(d$frame_digest, rows, design)
    if (is_null(part)) {
      return(NULL)
    }
    if (nrow(part$stages[[1L]]$pools) > 0L) {
      parts <- c(parts, list(cohort_digest_part(part, d, record)))
    }
  }
  if (length(parts) == 0L) {
    return(NULL)
  }
  tryCatch(merge_occasion_draw_digests(prior, parts), error = function(e) NULL)
}

#' The digest of a master whose panels contain several cohorts
#'
#' Every cohort drawn so far, its pools keyed by the occasion it opened at, on
#' the master's own stages. The master never closes, so this is the record
#' a design file keeps and a replay checks.
#' @noRd
cohort_master_digest <- function(master, draws) {
  prior <- master_executed_digest(master)
  if (
    is_null(prior) ||
      length(draws) == 0L ||
      any(vapply(draws, function(d) is_null(d$frame_digest), logical(1)))
  ) {
    return(NULL)
  }
  record <- sample_panel_record(master)
  parts <- lapply(draws, function(d) {
    cohort_digest_part(d$frame_digest, d, record)
  })
  tryCatch(
    merge_occasion_draw_digests(prior, parts),
    error = function(e) {
      warn_samplyr(
        c(
          "The frame digest could not be extended for this cohort.",
          "i" = cli_literal(conditionMessage(e))
        ),
        class = "samplyr_warning_digest_unavailable"
      )
      NULL
    }
  )
}

#' Key a draw's pools by the cohort it opened, under a schedule with cohorts
#' @noRd
cohort_digest_part <- function(part, draw, record) {
  if (!schedule_has_cohorts(record$schedule)) {
    return(part)
  }
  part$stages <- lapply(part$stages, function(stage) {
    stage$pools$cohort <- rep(as.integer(draw$occasion), nrow(stage$pools))
    stage
  })
  part
}

#' A master's digest cut to the stages the master itself executed
#'
#' A master with cohorts has the later stages of its draws in its
#' digest, and each new draw extends only the master's own stages.
#' @noRd
master_executed_digest <- function(master) {
  digest <- occasion_master_digest(master)
  if (is_null(digest)) {
    return(NULL)
  }
  executed <- get_stages_executed(master)
  ids <- vapply(digest$stages, function(s) s$stage_id, integer(1))
  if (all(ids %in% executed)) {
    return(digest)
  }
  digest$stages <- digest$stages[ids %in% executed]
  used <- vapply(digest$stages, function(s) s$frame_ref, integer(1))
  digest$frames <- Filter(function(f) f$frame_id %in% used, digest$frames)
  digest$version <- digest_schema_version(digest$stages)
  digest
}

#' One draw's later-stage records, cut to the pools containing some rows
#'
#' A pool belongs to one parent unit, so it is kept in full when any of its
#' selected units is among `rows`. Pools and units are renumbered, and each
#' stage's parents follow the units kept above it.
#' @noRd
filter_draw_digest <- function(part, rows, design) {
  rows <- as.data.frame(rows)
  unit_map <- NULL
  stages <- vector("list", length(part$stages))
  for (i in seq_along(part$stages)) {
    stage <- part$stages[[i]]
    selected <- stage$selected
    vars <- collect_ancestor_cluster_vars(design, stage$stage_id + 1L)
    if (
      is_null(selected) ||
        !"key" %in% names(selected) ||
        length(vars) == 0L ||
        !all(vars %in% names(rows))
    ) {
      return(NULL)
    }
    keys <- unique(digest_path_keys(rows, seq_len(nrow(rows)), vars))
    keep <- unique(selected$pool_id[selected$key %in% keys])
    kept <- subset_digest_stage(stage, keep, unit_map)
    stages[[i]] <- kept$stage
    unit_map <- kept$unit_map
  }
  part$stages <- stages
  part
}

#' A stage record restricted to some of its pools, renumbered
#' @noRd
subset_digest_stage <- function(stage, keep, parent_map = NULL) {
  pools <- stage$pools[stage$pools$pool_id %in% keep, , drop = FALSE]
  pool_map <- integer(max(c(0L, stage$pools$pool_id)))
  pool_map[pools$pool_id] <- seq_len(nrow(pools))
  pools$pool_id <- seq_len(nrow(pools))
  if (!is_null(parent_map)) {
    pools$parent_unit <- parent_map[pools$parent_unit]
  }
  rownames(pools) <- NULL

  cut <- function(tab) {
    if (is_null(tab) || nrow(tab) == 0L) {
      return(tab)
    }
    tab <- tab[tab$pool_id %in% keep, , drop = FALSE]
    tab$pool_id <- pool_map[tab$pool_id]
    rownames(tab) <- NULL
    tab
  }

  unit_map <- NULL
  units <- stage$units
  if (identical(stage$storage, "units") && !is_null(units)) {
    units <- cut(units)
    unit_map <- integer(max(c(0L, stage$units$unit_id)))
    unit_map[units$unit_id] <- seq_len(nrow(units))
    units$unit_id <- seq_len(nrow(units))
  }
  selected <- cut(stage$selected)
  if (!is_null(unit_map) && !is_null(selected)) {
    selected$unit_id <- unit_map[selected$unit_id]
  }

  stage$pools <- pools
  stage$units <- units
  stage$selected <- selected
  stage$chance_distribution <- cut(stage$chance_distribution)
  for (name in c("balance", "bounds")) {
    if (!is_null(stage$diagnostics[[name]])) {
      stage$diagnostics[[name]] <- cut(stage$diagnostics[[name]])
    }
  }
  list(stage = stage, unit_map = unit_map)
}

#' Stack per-occasion tables keyed by pool, renumbering pools and units
#' @noRd
stack_occasion_tables <- function(tabs, pool_maps, unit_maps = NULL) {
  parts <- lapply(seq_along(tabs), function(w) {
    x <- tabs[[w]]
    if (is_null(x) || nrow(x) == 0L) {
      return(NULL)
    }
    x$pool_id <- pool_maps[[w]][x$pool_id]
    if (!is_null(unit_maps)) {
      x$unit_id <- unit_maps[[w]][x$unit_id]
    }
    x
  })
  parts <- Filter(Negate(is_null), parts)
  if (length(parts) == 0L) {
    return(NULL)
  }
  out <- vctrs::vec_rbind(!!!parts)
  out <- out[order(out$pool_id, seq_len(nrow(out))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Method diagnostics for balanced and spatial stages
#'
#' Balance: per pool and auxiliary term, the population total, its
#' Horvitz-Thompson estimate from the selected units, and the
#' residual. Bounds: per bound() level, the expected count, the
#' adjacent-integer bounds, and the realized count. Spatial:
#' coordinate variable names, ranges, and duplicate-coordinate count.
#' @noRd
build_stage_diagnostics <- function(
  draw_spec,
  frame,
  records,
  is_cluster,
  ancestor_vars,
  cluster_vars
) {
  if (!is_balanced_method(draw_spec)) {
    return(NULL)
  }
  diagnostics <- list()

  aux_vars <- draw_spec$aux
  if (!is_null(aux_vars)) {
    # Balance cluster stages on cluster totals.
    lookup <- if (is_cluster) {
      key_vars <- c(ancestor_vars, cluster_vars)
      keys_all <- digest_path_keys(frame, seq_len(nrow(frame)), key_vars)
      function(v, rows) {
        sums <- tapply(frame[[v]], keys_all, sum)
        unname(sums[digest_path_keys(frame, rows, key_vars)])
      }
    } else {
      function(v, rows) frame[[v]][rows]
    }
    bal <- list()
    for (v in aux_vars) {
      for (i in seq_along(records)) {
        r <- records[[i]]
        x <- lookup(v, r$exec_rows)
        sel <- r$leaf$selected
        target <- sum(x)
        realized <- sum(x[sel] / r$leaf$chance[sel])
        bal[[length(bal) + 1L]] <- data.frame(
          pool_id = i,
          term = v,
          target = target,
          realized = realized,
          residual = realized - target
        )
      }
    }
    balance <- do.call(rbind, bal)
    rownames(balance) <- NULL
    diagnostics$balance <- balance
  }

  bound_vars <- draw_spec$bounds
  if (!is_null(bound_vars)) {
    bnd <- list()
    for (v in bound_vars) {
      for (i in seq_along(records)) {
        r <- records[[i]]
        values <- frame[[v]][r$exec_rows]
        chance <- r$leaf$chance
        sel <- r$leaf$selected
        for (level in unique(values)) {
          in_level <- values == level
          expected <- sum(chance[in_level])
          tol <- 1e-10 * (1 + abs(expected))
          lower <- floor(expected + tol)
          upper <- ceiling(expected - tol)
          realized <- sum(in_level[sel])
          bnd[[length(bnd) + 1L]] <- data.frame(
            pool_id = i,
            term = v,
            level = as.character(level),
            expected = expected,
            lower = lower,
            upper = upper,
            realized = realized,
            satisfied = realized >= lower && realized <= upper
          )
        }
      }
    }
    bounds <- do.call(rbind, bnd)
    rownames(bounds) <- NULL
    diagnostics$bounds <- bounds
  }

  spread_vars <- draw_spec$spread
  if (!is_null(spread_vars)) {
    all_rows <- unlist(
      lapply(records, function(r) r$rows),
      use.names = FALSE
    )
    coords <- frame[all_rows, spread_vars, drop = FALSE]
    ranges <- data.frame(
      variable = spread_vars,
      min = vapply(spread_vars, function(v) min(coords[[v]]), numeric(1)),
      max = vapply(spread_vars, function(v) max(coords[[v]]), numeric(1))
    )
    rownames(ranges) <- NULL
    diagnostics$spatial <- list(
      variables = spread_vars,
      dimensions = length(spread_vars),
      ranges = ranges,
      n_duplicate_coordinates = sum(duplicated(coords))
    )
  }

  if (length(diagnostics) == 0) NULL else diagnostics
}

#' The master's frame digest, if it still describes the master
#' @noRd
occasion_master_digest <- function(master) {
  digest <- read_frame_digest(master)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(NULL)
  }
  digest
}

#' Map an ex-ante walk's frames to its stages and resolve cluster nesting
#'
#' The schedule execution would use, without draws, after the reserve order
#' is checked. Returns the schedule and the design with its nesting resolved.
#' @noRd
exante_schedule <- function(design, frames, stages, call) {
  schedule <- stage_frame_schedule(
    design,
    frames,
    stages = stages,
    executed = NULL,
    draws = FALSE,
    call = call
  )
  check_reserve_order(design, schedule$stages, call = call)
  list(
    schedule = schedule,
    design = resolve_cluster_nesting(design, schedule$entries)
  )
}

#' The frame of each stage of an ex-ante walk, checked as at execution
#'
#' When a sample is reused as a frame, the new phase has its row positions
#' and hit numbers. Returns the schedule with those columns, the effective
#' frame of each entry, the same frames by stage (`n_stages` long) and the
#' supplied frame of each stage.
#' @noRd
exante_stage_frames <- function(design, schedule, first_frame, n_stages, call) {
  for (i in seq_along(schedule$entries)) {
    schedule$entries[[i]]$frame <- with_phase_carried_columns(
      schedule$entries[[i]]$frame
    )
  }
  stage_frames <- effective_register_frames(
    schedule,
    design,
    prn_record = phase_prn_record(first_frame, design, schedule$stages, call),
    call = call
  )
  by_stage <- vector("list", n_stages)
  frame_index <- integer(n_stages)
  for (i in seq_along(schedule$entries)) {
    stage <- schedule$entries[[i]]$stage
    by_stage[[stage]] <- stage_frames[[i]]
    frame_index[[stage]] <- schedule$entries[[i]]$frame_index
  }
  check_exante_stage_frames(design, by_stage, call = call)
  list(
    schedule = schedule,
    stage_frames = stage_frames,
    by_stage = by_stage,
    frame_index = frame_index
  )
}

#' Resolve one stage ex ante, qualifying a plain resolver error by its stage
#'
#' A samplyr error passes through unchanged.
#' @noRd
with_exante_stage_errors <- function(expr, stage_idx, call) {
  tryCatch(expr, error = function(e) {
    if (inherits(e, "samplyr_error")) {
      stop(e)
    }
    abort_samplyr(
      c(
        "Stage {stage_idx} could not be resolved before the draw.",
        "x" = "{conditionMessage(e)}"
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  })
}

#' The pool table of a digest stage, in its fixed column order
#'
#' Each pool's strata are read from the frame at its first row.
#' `parent_occurrence` and `n_reserve` are columns only when given.
#' `n_realized`, `scope` and `chance_status` may be one value for every pool.
#' @noRd
digest_pool_table <- function(
  pool_id,
  parent_unit,
  frame,
  first_rows,
  strata_vars,
  N,
  n_target,
  n_expected,
  n_realized,
  scope,
  chance_status,
  n_reserve = NULL,
  parent_occurrence = NULL
) {
  pools <- data.frame(pool_id = pool_id, parent_unit = parent_unit)
  if (!is_null(parent_occurrence)) {
    pools$parent_occurrence <- parent_occurrence
  }
  if (!is_null(strata_vars)) {
    pools <- cbind(pools, frame[first_rows, strata_vars, drop = FALSE])
    rownames(pools) <- NULL
  }
  n <- nrow(pools)
  pools$N <- as.integer(N)
  pools$n_target <- n_target
  if (!is_null(n_reserve)) {
    pools$n_reserve <- as.integer(n_reserve)
  }
  pools$n_expected <- n_expected
  pools$n_realized <- rep_len(n_realized, n)
  pools$scope <- rep_len(scope, n)
  pools$chance_status <- rep_len(chance_status, n)
  pools
}

#' The unit table of a digest stage, in its fixed column order
#'
#' Units are numbered within their pool by `counts`. `n_descendants` is a
#' column only when given.
#' @noRd
digest_unit_table <- function(
  unit_id,
  pool_id,
  counts,
  chance,
  is_certainty,
  n_descendants = NULL
) {
  units <- data.frame(
    unit_id = unit_id,
    pool_id = pool_id,
    unit_order = sequence(counts),
    chance = chance,
    is_certainty = is_certainty
  )
  if (!is_null(n_descendants)) {
    units$n_descendants <- n_descendants
  }
  units
}
