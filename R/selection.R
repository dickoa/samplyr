#' Selection trace nodes
#'
#' Every selection wrapper returns list(sample, trace). The trace tree records,
#' for each selection pool, the resolved vector of inclusion probabilities or
#' expected hits and the selected positions in executed order, captured before
#' the engine discards them. A pool leaf contains the vectors. Split and
#' clusters nodes record how the frame passed to a wrapper was partitioned, so
#' pool membership maps back to frame rows by composing `rows` indices down the
#' tree. Capture is observational: it never touches the random stream or the
#' selected sample.
#' @noRd
trace_pool <- function(
  N,
  n_target,
  chance,
  chance_kind,
  order_kind,
  selected,
  perm = NULL,
  cert_rule = integer(0),
  trace_mode = "full",
  compact = TRUE
) {
  if (identical(trace_mode, "none")) {
    return(NULL)
  }
  if (
    identical(trace_mode, "summary") &&
      compact &&
      length(chance) > 1L &&
      !anyNA(chance) &&
      all(chance == chance[[1L]])
  ) {
    chance <- chance[[1L]]
  }
  list(
    type = "pool",
    N = N,
    n_target = n_target,
    chance = chance,
    chance_kind = chance_kind,
    order_kind = order_kind,
    perm = perm,
    selected = selected,
    cert_rule = cert_rule
  )
}

#' One partition of a frame: `groups[[i]]` describes subset i and the
#' trace node produced on it. `rows` are positions into the frame the
#' partitioning wrapper received.
#' @noRd
trace_split <- function(by, groups) {
  list(type = "split", by = by, groups = groups)
}

#' @noRd
trace_group <- function(key, keys, rows, node) {
  list(key = key, keys = keys, rows = rows, node = node)
}

#' A cluster stage: the child node was produced on the one-row-per-
#' cluster frame. `keys`, `first_rows` and `sizes` are aligned with its
#' rows and map clusters back to the full frame.
#' @noRd
trace_clusters <- function(by, keys, first_rows, sizes, node) {
  list(
    type = "clusters",
    by = by,
    keys = keys,
    first_rows = first_rows,
    sizes = sizes,
    node = node
  )
}

#' Frame columns the cluster contract requires to be constant within
#' each cluster: the size measure, stratum labels, balancing or spreading
#' variables, the permanent random number, and any ordering controls.
#'
#' At a clustered stage, one representative row per cluster is read for the
#' selection, so a column in this set that varies within a cluster makes the
#' result depend on which descendant row happens to come first.
#' @noRd
cluster_invariant_vars <- function(frame, draw_spec, strata_vars) {
  intersect(
    c(
      draw_spec$mos,
      strata_vars,
      draw_spec$bounds %||% character(0),
      draw_spec$spread %||% character(0),
      draw_spec$prn %||% character(0),
      extract_control_vars(draw_spec$control)
    ),
    names(frame)
  )
}

#' The frame the cluster invariants are read on
#'
#' The size of a take-all stratum is not read, so its size column is not
#' required to be constant within a cluster there.
#' @noRd
invariant_frame <- function(frame, draw_spec, strata_vars) {
  mos <- draw_spec$mos
  if (
    is_null(mos) ||
      !mos %in% names(frame) ||
      !all(strata_vars %in% names(frame))
  ) {
    return(frame)
  }
  whole <- tryCatch(
    take_all_rows(frame, strata_vars, draw_spec),
    error = function(e) logical(nrow(frame))
  )
  if (any(whole)) {
    frame[[mos]][whole] <- NA
  }
  frame
}

#' Whether the clusters of every parent have constant invariant values
#'
#' At a later stage, clusters are selected within each parent unit, and
#' `cluster_plan()` checks each parent's rows. Counting once over the entire
#' frame, grouped by parent and cluster, gives the same answer, since no
#' parent can have fewer combinations than clusters. When this is FALSE,
#' the check per parent runs and reports the offending columns.
#' @noRd
cluster_invariants_hold <- function(
  frame,
  split_vars,
  cluster_vars,
  strata_vars,
  draw_spec
) {
  invariant_vars <- cluster_invariant_vars(frame, draw_spec, strata_vars)
  if (length(invariant_vars) == 0) {
    return(TRUE)
  }
  frame <- invariant_frame(frame, draw_spec, strata_vars)
  group_vars <- unique(c(split_vars, cluster_vars))
  vctrs::vec_unique_count(frame[, group_vars, drop = FALSE]) ==
    vctrs::vec_unique_count(
      frame[, unique(c(group_vars, invariant_vars)), drop = FALSE]
    )
}

#' @noRd
abort_cluster_invariants <- function(varying, cluster_vars) {
  abort_samplyr(
    c(
      "{.val {varying}} must be constant within each cluster defined by {.val {cluster_vars}}.",
      "i" = "Found clusters where {.val {varying}} varies across rows.",
      "i" = "Ensure the frame has one consistent value per cluster for these columns."
    ),
    call = NULL,
    class = "samplyr_error_frame_cluster_invariant"
  )
}

#' @noRd
sample_clusters <- function(
  frame,
  strata_spec,
  cluster_spec,
  draw_spec,
  trace_mode = "full",
  check_invariants = TRUE
) {
  rlang::local_error_call(caller_env())
  cluster_vars <- cluster_spec$vars
  plan <- memo_call(
    "cluster_plan",
    cluster_plan,
    frame,
    cluster_vars,
    strata_spec$vars,
    draw_spec,
    check_invariants
  )
  groups <- plan$groups
  cluster_indices <- groups$indices
  first_rows <- plan$first_rows
  cluster_frame <- plan$cluster_frame

  inner_trace_mode <- if (identical(trace_mode, "summary")) {
    "full"
  } else {
    trace_mode
  }
  res <- sample_units(
    cluster_frame,
    strata_spec,
    draw_spec,
    trace_mode = inner_trace_mode
  )
  list(
    sample = res$sample,
    trace = if (identical(trace_mode, "none")) {
      NULL
    } else {
      trace_clusters(
        by = cluster_vars,
        keys = groups$keys,
        first_rows = first_rows,
        sizes = lengths(cluster_indices),
        node = res$trace
      )
    }
  )
}


#' One row per cluster, checked for the values that must be constant
#'
#' Depends only on the frame and the specs, so the replicates of one
#' execution share it. `check_invariants = FALSE` when the caller has
#' checked them already, see `cluster_invariants_hold()`.
#' @noRd
cluster_plan <- function(
  frame,
  cluster_vars,
  strata_vars,
  draw_spec,
  check_invariants = TRUE
) {
  groups <- split_row_indices(frame, cluster_vars)
  cluster_indices <- groups$indices

  invariant_vars <- cluster_invariant_vars(frame, draw_spec, strata_vars)

  if (check_invariants && length(invariant_vars) > 0) {
    checked <- invariant_frame(frame, draw_spec, strata_vars)
    check_vars <- c(cluster_vars, invariant_vars)
    n_clusters <- length(cluster_indices)
    n_combos <- length(unique_key_loc(checked, check_vars))

    if (n_combos != n_clusters) {
      varying <- invariant_vars[vapply(
        invariant_vars,
        function(v) {
          nrow(distinct(checked, across(all_of(c(cluster_vars, v))))) !=
            n_clusters
        },
        logical(1)
      )]
      abort_cluster_invariants(varying, cluster_vars)
    }
  }

  first_rows <- first_row_indices_by_group(cluster_indices)
  cluster_frame <- frame[first_rows, , drop = FALSE]

  if (is_balanced_method(draw_spec) && !is_null(draw_spec$aux)) {
    for (v in draw_spec$aux) {
      cluster_frame[[v]] <- vapply(
        cluster_indices,
        function(idx) {
          sum(frame[[v]][idx])
        },
        numeric(1)
      )
    }
  }

  list(
    groups = groups,
    first_rows = first_rows,
    cluster_frame = cluster_frame
  )
}

#' @noRd
sample_within_clusters <- function(
  frame,
  strata_spec,
  draw_spec,
  cluster_vars,
  trace_mode = "full",
  levels = list()
) {
  rlang::local_error_call(caller_env())
  here <- current_env()
  groups <- split_row_indices(frame, cluster_vars)
  indices_list <- groups$indices
  # Report display labels rather than encoded group keys.
  parent_labels <- path_labels(groups$key_df, cluster_vars, levels)

  scalar_n <- is_null(strata_spec) &&
    !is_null(draw_spec$n) &&
    length(draw_spec$n) == 1 &&
    is_integerish_numeric(draw_spec$n)
  index_draw <- scalar_n &&
    is_equal_index_draw(
      draw_spec,
      rep.int(draw_spec$n, length(indices_list)),
      lengths(indices_list)
    )
  if (scalar_n && (is_simple_srswor_draw(draw_spec) || index_draw)) {
    res <- if (index_draw) {
      sample_equal_by_group_indices(
        frame,
        indices_list,
        rep.int(draw_spec$n, length(indices_list)),
        draw_spec,
        trace_mode = trace_mode,
        pool_keys = parent_labels
      )
    } else {
      sample_srswor_by_group_indices(
        frame,
        indices_list,
        rep.int(as.integer(round(draw_spec$n)), length(indices_list)),
        trace_mode = trace_mode,
        pool_keys = parent_labels,
        prn = draw_spec$prn
      )
    }
    result <- res$sample
    if (nrow(result) > 0) {
      result$.sample_id <- seq_len(nrow(result))
    }
    trace_groups <- if (identical(trace_mode, "none")) {
      NULL
    } else {
      lapply(seq_along(indices_list), function(i) {
        trace_group(
          key = groups$keys[[i]],
          keys = NULL,
          rows = indices_list[[i]],
          node = res$leaves[[i]]
        )
      })
    }
    return(list(
      sample = result,
      trace = if (identical(trace_mode, "none")) {
        NULL
      } else {
        trace_split(by = cluster_vars, groups = trace_groups)
      }
    ))
  }

  # The declared variance strata travel with the rows for the singleton count.
  cols <- union(
    selection_columns(frame, strata_spec$vars, draw_spec),
    intersect(strata_spec$variance_strata, names(frame))
  )
  row_col <- selection_row_column(names(frame))
  read_parent <- parent_table_reader(
    draw_spec,
    strata_spec,
    frame,
    cluster_vars
  )
  results_list <- lapply(seq_along(indices_list), function(i) {
    rlang::local_error_call(here)
    data <- narrow_rows(frame, indices_list[[i]], cols, row_col)
    # The rows of the stage's tables that can name this parent.
    spec <- read_parent(frame[indices_list[[i]], cluster_vars, drop = FALSE])
    qualify_pool_events(
      sample_units(
        data,
        spec$strata,
        resolve_parent_draw_spec(spec$draw, data),
        trace_mode = trace_mode
      ),
      parent_labels[[i]]
    )
  })

  result <- widen_drawn(
    frame,
    lapply(results_list, function(r) r$sample),
    cols,
    row_col
  )
  if (nrow(result) > 0) {
    result$.sample_id <- seq_len(nrow(result))
  }
  trace_groups <- if (identical(trace_mode, "none")) {
    NULL
  } else {
    lapply(seq_along(indices_list), function(i) {
      trace_group(
        key = groups$keys[[i]],
        keys = NULL,
        rows = indices_list[[i]],
        node = results_list[[i]]$trace
      )
    })
  }
  list(
    sample = result,
    trace = if (identical(trace_mode, "none")) {
      NULL
    } else {
      trace_split(by = cluster_vars, groups = trace_groups)
    }
  )
}

#' @noRd
sample_units <- function(frame, strata_spec, draw_spec, trace_mode = "full") {
  rlang::local_error_call(caller_env())
  if (!is_null(strata_spec)) {
    sample_stratified(frame, strata_spec, draw_spec, trace_mode = trace_mode)
  } else {
    sample_unstratified(frame, draw_spec, trace_mode = trace_mode)
  }
}

#' @noRd
is_simple_srswor_draw <- function(draw_spec) {
  identical(draw_spec$method, "srswor") &&
    is_null(draw_spec$reserve) &&
    is_null(draw_spec$mos) &&
    is_null(draw_spec$control) &&
    is_null(draw_spec$certainty_size) &&
    is_null(draw_spec$certainty_prop)
}

#' Whether an equal-probability draw can run on row indices alone
#'
#' Systematic sampling and a reserve list depend only on each pool's size
#' and sample size, as plain `srswor` does. A sample size below 2 at a
#' reserve stage is checked by `draw_sample()`, which stops with an error
#' that identifies the pool.
#' @noRd
is_equal_index_draw <- function(draw_spec, n_per_group, group_sizes) {
  if (
    !draw_spec$method %in% c("srswor", "systematic") ||
      is_simple_srswor_draw(draw_spec) ||
      !is_null(draw_spec$mos) ||
      !is_null(draw_spec$control) ||
      !is_null(draw_spec$prn) ||
      !is_null(draw_spec$method_type) ||
      !is_null(draw_spec$certainty_size) ||
      !is_null(draw_spec$certainty_prop) ||
      !is_null(draw_spec$certainty_ids)
  ) {
    return(FALSE)
  }
  is_null(draw_spec$reserve) ||
    !any(n_per_group < 2 & group_sizes > n_per_group, na.rm = TRUE)
}

#' Systematic or reserve-list draws of many pools from their row indices
#'
#' Each pool is drawn as in `draw_sample()` and `draw_reserve_list()`, with the
#' same calls in the same order, so the random stream, the rows, their columns
#' and the trace leaves are the same. The rows are sliced from the frame once.
#' @noRd
sample_equal_by_group_indices <- function(
  frame,
  indices_list,
  n_per_group,
  draw_spec,
  trace_mode = "full",
  pool_keys = NULL
) {
  group_sizes <- lengths(indices_list)
  reserve <- draw_spec$reserve
  systematic <- identical(draw_spec$method, "systematic")
  if (!is_null(pool_keys)) {
    capped <- n_per_group > group_sizes
    capped[is.na(capped)] <- FALSE
    if (any(capped)) {
      signal_population_cap(
        pool_keys = pool_keys[capped],
        n_capped = sum(capped),
        n_pools = length(indices_list),
        n_requested = sum(as.double(n_per_group)),
        n_actual = sum(pmin(as.integer(n_per_group), group_sizes)),
        n_available = sum(group_sizes)
      )
    }
  }
  rows <- vector("list", length(indices_list))
  weights <- vector("list", length(indices_list))
  fpc <- vector("list", length(indices_list))
  ranks <- vector("list", length(indices_list))
  leaves <- vector("list", length(indices_list))
  for (i in seq_along(indices_list)) {
    N <- group_sizes[[i]]
    n <- n_per_group[[i]]
    asked <- if (is_null(reserve)) n else min(n + reserve, N)
    m <- min(asked, N)
    idx <- if (systematic) {
      sondage::equal_prob_wor(N, m, method = "systematic")$sample
    } else {
      srswor_rows(N, m)
    }
    pik <- rep(m / N, N)
    rows[[i]] <- indices_list[[i]][idx]
    weights[[i]] <- 1 / pik[idx]
    fpc[[i]] <- rep.int(N, length(idx))
    leaf <- trace_pool(
      N = N,
      n_target = as.double(asked),
      chance = pik,
      chance_kind = "inclusion_probability",
      order_kind = "input",
      selected = idx,
      perm = NULL,
      trace_mode = trace_mode,
      compact = TRUE
    )
    if (!is_null(reserve)) {
      k <- length(idx)
      take <- min(n, k)
      release <- integer(k)
      if (k > 0L) {
        release[sample.int(k)] <- seq_len(k)
      }
      ranks[[i]] <- pmax(release - as.integer(take), 0L)
      if (!is_null(leaf)) {
        leaf$n_target <- as.double(n)
        leaf$n_reserve <- as.integer(k - take)
      }
    }
    leaves[i] <- list(leaf)
  }
  result <- vctrs::vec_slice(frame, unlist(rows, use.names = FALSE))
  if (!is_null(reserve)) {
    result$.reserve <- unlist(ranks, use.names = FALSE) %||% integer(0)
  }
  result$.weight <- unlist(weights, use.names = FALSE) %||% numeric(0)
  result$.fpc <- unlist(fpc, use.names = FALSE) %||% integer(0)
  list(
    sample = result,
    leaves = if (identical(trace_mode, "none")) NULL else leaves
  )
}

#' @noRd
sample_srswor_by_group_indices <- function(
  frame,
  indices_list,
  n_per_group,
  trace_mode = "full",
  pool_keys = NULL,
  prn = NULL
) {
  prn_vals <- if (!is_null(prn)) frame[[prn]]
  group_sizes <- lengths(indices_list)
  n_actual <- pmin(as.integer(n_per_group), group_sizes)
  n_actual[is.na(n_actual) | n_actual <= 0L] <- 0L

  # `pool_keys` prevents duplicate capped-stratum reports.
  if (!is_null(pool_keys)) {
    capped <- as.integer(n_per_group) > group_sizes
    capped[is.na(capped)] <- FALSE
    if (any(capped)) {
      signal_population_cap(
        pool_keys = pool_keys[capped],
        n_capped = sum(capped),
        n_pools = length(indices_list),
        n_requested = sum(as.double(n_per_group)),
        n_actual = sum(n_actual),
        n_available = sum(group_sizes)
      )
    }
  }
  ends <- cumsum(n_actual)
  starts <- ends - n_actual + 1L
  selected_rows <- integer(sum(n_actual))
  weights <- numeric(sum(n_actual))
  fpc <- numeric(sum(n_actual))
  leaves <- if (identical(trace_mode, "none")) {
    NULL
  } else {
    vector("list", length(indices_list))
  }

  for (i in seq_along(indices_list)) {
    idxs <- indices_list[[i]]
    N_i <- group_sizes[[i]]
    n_target <- n_per_group[[i]]
    n_i <- n_actual[[i]]

    if (n_i == 0L || N_i == 0L) {
      if (!identical(trace_mode, "none")) {
        leaves[[i]] <- trace_pool(
          N = N_i,
          n_target = n_target,
          chance = if (identical(trace_mode, "summary")) 0 else numeric(N_i),
          chance_kind = "inclusion_probability",
          order_kind = "input",
          selected = integer(0),
          trace_mode = trace_mode
        )
      }
      next
    }

    local_idx <- srswor_rows(N_i, n_i, prn_vals[idxs])
    out <- seq.int(starts[[i]], ends[[i]])
    selected_rows[out] <- idxs[local_idx]
    weights[out] <- N_i / n_i
    fpc[out] <- N_i
    if (!identical(trace_mode, "none")) {
      leaves[[i]] <- trace_pool(
        N = N_i,
        n_target = n_target,
        chance = if (identical(trace_mode, "summary")) {
          n_i / N_i
        } else {
          rep.int(n_i / N_i, N_i)
        },
        chance_kind = "inclusion_probability",
        order_kind = "input",
        selected = local_idx,
        trace_mode = trace_mode
      )
    }
  }

  if (length(selected_rows) == 0L) {
    empty <- frame[0, , drop = FALSE]
    empty$.weight <- numeric(0)
    empty$.fpc <- numeric(0)
    return(list(sample = empty, leaves = leaves))
  }

  result <- frame[selected_rows, , drop = FALSE]
  result$.weight <- weights
  result$.fpc <- fpc
  list(sample = result, leaves = leaves)
}

#' @noRd
sample_stratified <- function(
  frame,
  strata_spec,
  draw_spec,
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  res <- sample_stratified_impl(frame, strata_spec, draw_spec, trace_mode)
  signal_singleton_strata(
    frame,
    strata_spec$vars,
    res$sample,
    draw_spec,
    label_vars = strata_label_vars(strata_spec),
    alloc = strata_spec$alloc,
    variance_strata = strata_spec$variance_strata
  )
  signal_certainty_selected(
    frame,
    strata_spec$vars,
    res$sample,
    draw_spec,
    label_vars = strata_label_vars(strata_spec)
  )
  res
}

#' Report strata with one unit selected outside certainty
#'
#' For a fixed-size draw without replacement, the variance of a stratum can be
#' estimated only with two selections or more. With one, survey stops with "only
#' one PSU", replicate methods have no unit to resample, and the export reports
#' the problem after the selection. `execute()` reports it while the allocation
#' can still change. Certainty units are moved to a separate take-all stratum at
#' export, so the count is of the units drawn outside certainty, and a stratum
#' whose remainder is a census has no variance to estimate. Where the variance
#' is read in variance strata, declared or from a bridge stage with one PSU per
#' zone, the count is per variance stratum and the variance strata with one
#' selection are reported. `alloc` identifies the allocation method that set the
#' sizes, if any.
#' @noRd
signal_singleton_strata <- function(
  frame,
  strata_vars,
  sample,
  draw_spec,
  label_vars = strata_vars,
  alloc = NULL,
  variance_strata = NULL
) {
  if (
    !is_wor_method(draw_spec) ||
      is_random_size_method(draw_spec) ||
      nrow(sample) == 0L
  ) {
    return(invisible(NULL))
  }
  certain <- if (".certainty" %in% names(sample)) {
    !is.na(sample$.certainty) & sample$.certainty
  } else {
    rep(FALSE, nrow(sample))
  }
  counted <- memo_call("pool_population", pool_population, frame, strata_vars)
  pools <- counted$pools
  pool_keys <- counted$pool_keys
  population <- counted$population
  # Sampled rows come from the frame, so each matches one of its pools.
  sample_pool <- vctrs::vec_match(sample[, strata_vars, drop = FALSE], pools)
  sample_pool <- if (anyNA(sample_pool)) {
    match(make_group_key(sample, strata_vars), pool_keys)
  } else {
    match(pool_keys, pool_keys)[sample_pool]
  }
  n_certain <- tabulate(sample_pool[certain], length(pool_keys))
  n_drawn <- tabulate(sample_pool[!certain], length(pool_keys))
  single <- n_drawn == 1L & population - n_certain > 1L
  group <- if (".variance_stratum" %in% names(sample)) sample$.variance_stratum
  if (draws_one_per_zone(draw_spec) && !is_null(group)) {
    # One PSU per zone: the variance strata fixed before selection, which
    # may cross strata, are what needs two selections.
    drawn <- !certain & !is.na(group)
    per_group <- tabulate(group[drawn], max(c(0L, group[drawn])))
    alone <- drawn & per_group[group] == 1L
    single <- tabulate(sample_pool[alone], length(pool_keys)) > 0L
  }
  if (!is_null(variance_strata) && all(variance_strata %in% names(frame))) {
    # Two selections are required in each declared variance stratum, not in
    # each design stratum. A pool's group is read from its first row.
    pool_row <- vctrs::vec_match(pools, frame[strata_vars])
    group <- vctrs::vec_group_id(
      frame[pool_row, variance_strata, drop = FALSE]
    )[sample_pool]
    # A take-all pool has no variance and is exported in a separate cell.
    drawn <- !certain & (n_drawn < population - n_certain)[sample_pool]
    per_group <- tabulate(group[drawn], max(c(0L, group)))
    alone <- drawn & per_group[group] == 1L
    single <- tabulate(sample_pool[alone], length(pool_keys)) > 0L
  }
  if (!any(single)) {
    return(invisible(NULL))
  }
  signal_selection_event(
    "singleton_pool",
    pool_keys = format_key_labels(
      pools[single, , drop = FALSE],
      label_vars
    ),
    n_singleton = sum(single),
    alloc = alloc
  )
  invisible(NULL)
}

#' Report units selected with certainty by their size in a fixed-size PPS
#' draw
#'
#' Calibration sets a unit's inclusion probability to 1 when its share of the
#' pool's size is above `1 / n`, and no rule in the design states it. A stage
#' that states a rule (`certainty_size`, `certainty_prop` or a certainty
#' plan) is not reported, and neither is a take-all pool.
#' @noRd
signal_certainty_selected <- function(
  frame,
  strata_vars,
  sample,
  draw_spec,
  label_vars = strata_vars
) {
  if (
    !identical(mos_route(draw_spec), "calibrated") ||
      is_multi_hit_method(draw_spec) ||
      !is_null(draw_spec$certainty_size) ||
      !is_null(draw_spec$certainty_prop) ||
      !is_null(draw_spec$certainty_plan) ||
      nrow(sample) == 0L ||
      !".certainty" %in% names(sample)
  ) {
    return(invisible(NULL))
  }
  certain <- !is.na(sample$.certainty) & sample$.certainty
  if (!any(certain)) {
    return(invisible(NULL))
  }
  if (length(strata_vars) == 0L) {
    if (sum(certain) >= nrow(frame)) {
      return(invisible(NULL))
    }
    signal_selection_event(
      "certainty_selected",
      pool_keys = character(0),
      n_certain = sum(certain),
      n_pools = 1L
    )
    return(invisible(NULL))
  }
  counted <- memo_call("pool_population", pool_population, frame, strata_vars)
  pools <- counted$pools
  pool_keys <- counted$pool_keys
  sample_pool <- match(make_group_key(sample, strata_vars), pool_keys)
  n_certain <- tabulate(sample_pool[certain], length(pool_keys))
  # The units of a take-all pool are certain because of the pool's size.
  hit <- n_certain > 0L & n_certain < counted$population
  if (!any(hit)) {
    return(invisible(NULL))
  }
  signal_selection_event(
    "certainty_selected",
    pool_keys = format_key_labels(pools[hit, , drop = FALSE], label_vars),
    n_certain = sum(n_certain[hit]),
    n_pools = length(pool_keys)
  )
  invisible(NULL)
}

#' Strata given a positive sample size in an explicit `n` that a parent lacks
#'
#' Only a named vector or a data frame identifies strata. Stratum variables that
#' repeat the parent (excluded from `label_vars`) select the table rows for this
#' parent, as in a per-parent sample size table. Values compare as text, so a
#' named vector matches a numeric or factor column. Rows are matched on the
#' collision-safe group key and labeled only once found missing.
#' @noRd
absent_named_strata <- function(frame, strata_vars, label_vars, n) {
  label_vars <- intersect(label_vars, strata_vars)
  if (length(label_vars) == 0L || nrow(frame) == 0L) {
    return(character(0))
  }
  named <- if (is.data.frame(n) && all(strata_vars %in% names(n))) {
    n[!is.na(n$n) & n$n > 0, strata_vars, drop = FALSE]
  } else if (is.numeric(n) && !is_null(names(n)) && length(strata_vars) == 1L) {
    stats::setNames(
      data.frame(names(n)[!is.na(n) & n > 0], stringsAsFactors = FALSE),
      strata_vars
    )
  }
  if (is_null(named) || nrow(named) == 0L) {
    return(character(0))
  }
  named <- resolve_stratum_columns(named, frame, strata_vars)
  parent_vars <- setdiff(strata_vars, label_vars)
  if (length(parent_vars) > 0L) {
    here <- make_group_key(frame, parent_vars)
    named <- named[make_group_key(named, parent_vars) %in% here, , drop = FALSE]
  }
  wanted <- make_group_key(named, label_vars)
  missing <- !wanted %in% make_group_key(frame, label_vars) &
    !duplicated(wanted)
  key_labels(named[missing, , drop = FALSE], label_vars)
}

#' The pools of a frame, their keys and their row counts
#' @noRd
pool_population <- function(frame, strata_vars) {
  # Key the pools only. Rows of one vctrs group share their key.
  frame_keys <- frame[, strata_vars, drop = FALSE]
  pools <- vctrs::vec_unique(frame_keys)
  pool_keys <- make_group_key(pools, strata_vars)
  population <- tabulate(
    match(pool_keys, pool_keys)[vctrs::vec_group_id(frame_keys)],
    length(pool_keys)
  )
  list(pools = pools, pool_keys = pool_keys, population = population)
}

#' @noRd
sample_stratified_impl <- function(
  frame,
  strata_spec,
  draw_spec,
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  strata_vars <- strata_spec$vars
  plan <- memo_call("stratum_plan", stratum_plan, frame, strata_spec, draw_spec)
  groups <- plan$groups
  stratum_info <- plan$stratum_info

  if (
    identical(draw_spec$method, "cube") ||
      isTRUE(draw_spec$method_supports_strata)
  ) {
    return(draw_balanced_stratified(
      frame,
      groups,
      stratum_info,
      strata_vars,
      draw_spec,
      trace_mode = trace_mode
    ))
  }

  index_draw <- is_equal_index_draw(
    draw_spec,
    stratum_info$.n_h,
    lengths(groups$indices)
  )
  if (is_simple_srswor_draw(draw_spec) || index_draw) {
    res <- if (index_draw) {
      sample_equal_by_group_indices(
        frame,
        groups$indices,
        stratum_info$.n_h,
        draw_spec,
        trace_mode = trace_mode
      )
    } else {
      sample_srswor_by_group_indices(
        frame,
        groups$indices,
        as.integer(stratum_info$.n_h),
        trace_mode = trace_mode,
        prn = draw_spec$prn
      )
    }
    result <- res$sample
    result$.sample_id <- seq_len(nrow(result))
    trace_groups <- if (identical(trace_mode, "none")) {
      NULL
    } else {
      lapply(seq_along(groups$indices), function(i) {
        idxs <- groups$indices[[i]]
        trace_group(
          key = groups$keys[[i]],
          keys = frame[idxs[1], strata_vars, drop = FALSE],
          rows = idxs,
          node = res$leaves[[i]]
        )
      })
    }
    return(list(
      sample = result,
      trace = if (identical(trace_mode, "none")) {
        NULL
      } else {
        trace_split(by = strata_vars, groups = trace_groups)
      }
    ))
  }

  draw_lookup <- prepare_stratum_draw_lookup(draw_spec, strata_vars, frame)
  cols <- selection_columns(frame, strata_vars, draw_spec)
  row_col <- selection_row_column(names(frame))
  # Replicates keep every stratum's rows. A single run builds one at a time.
  parts <- if (replicate_memo_active()) {
    memo_call(
      "stratum_parts",
      stratum_parts,
      frame,
      groups,
      strata_vars,
      draw_spec
    )
  }
  results_list <- lapply(seq_along(groups$indices), function(i) {
    idxs <- groups$indices[[i]]
    stratum_key <- groups$keys[[i]]
    part <- parts[[i]] %||%
      stratum_part(
        frame,
        idxs,
        stratum_key,
        strata_vars,
        draw_spec,
        draw_lookup,
        cols,
        row_col
      )
    data <- part$data

    n_h <- stratum_info$.n_h[[i]]
    if (is_null(n_h) || length(n_h) == 0 || is.na(n_h)) {
      abort_internal(
        "Could not determine sample size for stratum {.val {stratum_key}}",
        call = current_env()
      )
    }

    N_h <- nrow(data)
    keys <- part$keys
    stratum_draw_spec <- part$draw_spec

    stratum_label <- key_labels(keys, strata_label_vars(strata_spec))
    # Qualify draw events by stratum and outer parent.
    res <- qualify_pool_events(
      withCallingHandlers(
        draw_sample(data, n_h, stratum_draw_spec, trace_mode = trace_mode),
        error = function(e) {
          where <- cli::format_inline("In stratum {.val {stratum_label}}")
          if (
            inherits(e, "rlang_error") &&
              (is_null(e$body) || is.character(e$body))
          ) {
            e$body <- c(e$body, i = where)
            e$call <- NULL
            stop(e)
          }
          abort_samplyr(
            c("{conditionMessage(e)}", "i" = "{where}"),
            call = NULL,
            class = "samplyr_error_method_failed"
          )
        }
      ),
      stratum_label
    )
    selected <- res$sample
    selected$.weight <- 1 / selected$.pik
    selected$.pik <- NULL
    selected$.fpc <- if (is_multi_hit_method(draw_spec)) {
      rep.int(Inf, nrow(selected))
    } else {
      rep.int(N_h, nrow(selected))
    }
    list(
      sample = selected,
      group = if (identical(trace_mode, "none")) {
        NULL
      } else {
        trace_group(
          key = stratum_key,
          keys = keys,
          rows = idxs,
          node = res$trace
        )
      }
    )
  })

  result <- widen_drawn(
    frame,
    lapply(results_list, function(r) r$sample),
    cols,
    row_col
  )

  result$.sample_id <- seq_len(nrow(result))
  list(
    sample = result,
    trace = if (identical(trace_mode, "none")) {
      NULL
    } else {
      trace_split(
        by = strata_vars,
        groups = lapply(results_list, function(r) r$group)
      )
    }
  )
}

#' Pools, their sizes and their allocated sizes
#'
#' Depends only on the frame and the specs, so the replicates of one
#' execution share it. Signals the allocation and population-cap events.
#' @noRd
stratum_plan <- function(frame, strata_spec, draw_spec) {
  rlang::local_error_call(caller_env())
  strata_vars <- strata_spec$vars
  groups <- split_row_indices(frame, strata_vars)
  stratum_info <- stratum_info_from_groups(frame, strata_vars, groups$indices)

  # Signal only during selection to avoid replay duplicates.
  stratum_info <- calculate_stratum_sizes(
    stratum_info,
    strata_spec,
    draw_spec,
    signal = TRUE
  )
  # A stratum the parent inherits picks its rows of the table.
  absent <- absent_named_strata(
    frame,
    strata_vars,
    setdiff(strata_label_vars(strata_spec), strata_spec$inherited_vars),
    draw_spec$n
  )
  if (length(absent) > 0L) {
    signal_selection_event(
      "absent_strata",
      pool_keys = absent,
      n_absent = length(absent)
    )
  }

  if (!is_multi_hit_method(draw_spec)) {
    capped <- stratum_info$.n_h > stratum_info$.N_h
    if (any(capped)) {
      # Store full keys and let the reporter truncate them.
      keys <- format_key_labels(
        stratum_info[capped, , drop = FALSE],
        strata_label_vars(strata_spec)
      )
      if (is_random_size_method(draw_spec)) {
        signal_nominal_cap(
          pool_keys = keys,
          n_capped = sum(capped),
          n_pools = nrow(stratum_info),
          n_requested = sum(as.double(stratum_info$.n_h)),
          n_available = sum(pmin(stratum_info$.n_h, stratum_info$.N_h))
        )
      } else {
        signal_population_cap(
          pool_keys = keys,
          n_capped = sum(capped),
          n_pools = nrow(stratum_info),
          n_requested = sum(as.double(stratum_info$.n_h)),
          n_actual = sum(pmin(stratum_info$.n_h, stratum_info$.N_h)),
          # In a census, every reachable unit of every stratum is selected.
          n_available = sum(stratum_info$.N_h)
        )
      }
    }
  }

  list(groups = groups, stratum_info = stratum_info)
}

#' Frame columns read for a pool's draw
#'
#' Only these columns are read for the draw in a stratum or a parent unit, so
#' copying, ordering and subsetting the pool costs the same however wide the
#' frame is. Execution has already checked that every `control` variable is a
#' frame column. Every column is kept when `control_reads_named_columns()`
#' returns `FALSE` for a `control`, since the control may read a column by name
#' at run time, as `get("x")` does.
#' @noRd
selection_columns <- function(frame, strata_vars, draw_spec) {
  control <- draw_spec$control
  if (!all(vapply(control, control_reads_named_columns, logical(1)))) {
    return(names(frame))
  }
  control_vars <- lapply(control, function(q) all.vars(quo_get_expr(q)))
  intersect(
    names(frame),
    c(
      strata_vars,
      draw_spec$mos,
      draw_spec$prn,
      draw_spec$aux,
      draw_spec$spread,
      draw_spec$bounds,
      draw_spec$certainty_plan$id_var,
      unlist(control_vars)
    )
  )
}

#' Whether a `control` reads only the columns it names
#'
#' True for the grammar `draw()` documents: column names combined with
#' `c()`, `desc()` and `serp()`. `control_order()` strips a top-level
#' `desc()` without calling it. Every other call is evaluated with the
#' functions of the quosure's environment, so each must be the function
#' samplyr expects, not a local one of the same name.
#' @noRd
control_reads_named_columns <- function(quo) {
  expr <- quo_get_expr(quo)
  if (is_call(expr, "desc", n = 1L, ns = c("", "dplyr"))) {
    expr <- expr[[2L]]
  }
  control_names_its_columns(expr, quo_get_env(quo))
}

#' @noRd
control_names_its_columns <- function(expr, env) {
  if (is.symbol(expr)) {
    return(TRUE)
  }
  trusted <- list(c = base::c, desc = dplyr::desc, serp = serp)
  if (!is.call(expr) || !is.symbol(expr[[1L]])) {
    return(FALSE)
  }
  fn <- as.character(expr[[1L]])
  fn %in%
    names(trusted) &&
    identical(
      rlang::env_get(env, fn, default = NULL, inherit = TRUE),
      trusted[[fn]]
    ) &&
    all(vapply(
      as.list(expr)[-1L],
      control_names_its_columns,
      logical(1),
      env = env
    ))
}

#' A column name for frame row positions, distinct from the frame's names
#'
#' Distinct from every frame column, not only the narrow ones, so a
#' `control` that reads a column by name cannot reach the positions.
#' @noRd
selection_row_column <- function(taken) {
  name <- ".row"
  while (name %in% taken) {
    name <- paste0(".", name)
  }
  name
}

#' A frame's `cols` at rows `idxs`, with the row positions in `row_col`
#' @noRd
narrow_rows <- function(frame, idxs, cols, row_col) {
  data <- vctrs::new_data_frame(
    lapply(setNames(cols, cols), function(col) {
      vctrs::vec_slice(frame[[col]], idxs)
    }),
    n = length(idxs)
  )
  data[[row_col]] <- idxs
  data
}

#' The frame rows that draws on narrow rows selected
#'
#' Takes the selected rows from the frame in one slice and appends the
#' columns the draws added, in the order they added them.
#' @noRd
widen_drawn <- function(frame, samples, cols, row_col) {
  drawn <- vctrs::vec_rbind(!!!samples)
  result <- vctrs::vec_slice(frame, drawn[[row_col]])
  for (col in setdiff(names(drawn), c(cols, row_col))) {
    result[[col]] <- drawn[[col]]
  }
  result
}

#' One stratum's narrow rows, keys and resolved draw specification
#' @noRd
stratum_part <- function(
  frame,
  idxs,
  stratum_key,
  strata_vars,
  draw_spec,
  lookup,
  cols,
  row_col
) {
  data <- narrow_rows(frame, idxs, cols, row_col)
  keys <- frame[idxs[1], strata_vars, drop = FALSE]
  list(
    data = data,
    keys = keys,
    draw_spec = resolve_stratum_draw_spec(
      draw_spec = draw_spec,
      keys = keys,
      strata_vars = strata_vars,
      stratum_key = stratum_key,
      lookup = lookup
    )
  )
}

#' @noRd
stratum_parts <- function(frame, groups, strata_vars, draw_spec) {
  lookup <- prepare_stratum_draw_lookup(draw_spec, strata_vars, frame)
  cols <- selection_columns(frame, strata_vars, draw_spec)
  row_col <- selection_row_column(names(frame))
  lapply(seq_along(groups$indices), function(i) {
    stratum_part(
      frame,
      groups$indices[[i]],
      groups$keys[[i]],
      strata_vars,
      draw_spec,
      lookup,
      cols,
      row_col
    )
  })
}

#' One balanced draw over all strata (single call to sondage::balanced_wor)
#'
#' Serves the stratified cube and registered methods that declare
#' `supports_strata = TRUE`.
#' @noRd
draw_balanced_stratified <- function(
  frame,
  groups,
  stratum_info,
  strata_vars,
  draw_spec,
  trace_mode = "full"
) {
  N <- nrow(frame)
  mos <- draw_spec$mos
  aux_vars <- draw_spec$aux

  pik <- numeric(N)
  fpc_vec <- numeric(N)
  strata_int <- integer(N)
  lookup <- prepare_stratum_draw_lookup(draw_spec, strata_vars, frame)

  for (i in seq_along(groups$indices)) {
    idxs <- groups$indices[[i]]
    n_h <- stratum_info$.n_h[[i]]
    N_h <- stratum_info$.N_h[[i]]
    n_h <- min(n_h, N_h)

    if (!is_null(mos)) {
      # Each stratum has a separate draw, which marks a take-all stratum.
      pool_draw <- resolve_stratum_draw_spec(
        draw_spec,
        frame[idxs[1], strata_vars, drop = FALSE],
        strata_vars,
        groups$keys[[i]],
        lookup
      )
      pik[idxs] <- mos_chances(frame[[mos]][idxs], n_h, pool_draw)$pik
    } else {
      pik[idxs] <- rep(n_h / N_h, N_h)
    }
    fpc_vec[idxs] <- N_h
    strata_int[idxs] <- i
  }

  aux_mat <- if (!is_null(aux_vars)) {
    as.matrix(frame[, aux_vars, drop = FALSE])
  } else {
    NULL
  }

  perms <- lapply(groups$indices, function(idxs) {
    selection_order(frame[idxs, , drop = FALSE], draw_spec)
  })
  row_order <- if (is_null(draw_spec$control)) {
    order(strata_int)
  } else {
    unlist(Map(`[`, groups$indices, perms), use.names = FALSE)
  }
  pik_sorted <- pik[row_order]
  strata_sorted <- strata_int[row_order]
  aux_sorted <- if (!is_null(aux_mat)) {
    aux_mat[row_order, , drop = FALSE]
  } else {
    NULL
  }

  if (!is_null(draw_spec$bounds)) {
    bounds <- compile_count_bounds(
      frame[row_order, , drop = FALSE],
      pik_sorted,
      draw_spec$bounds,
      strata = strata_sorted
    )
    aux_bounded <- interact_strata_cube_aux(
      pik_sorted,
      aux_sorted,
      strata_sorted
    )
    res <- draw_cube_with_bounds(pik_sorted, aux_bounded, bounds)
  } else {
    spread_sorted <- if (!is_null(draw_spec$spread)) {
      as.matrix(frame[row_order, draw_spec$spread, drop = FALSE])
    } else {
      NULL
    }
    prn_sorted <- if (!is_null(draw_spec$prn)) {
      frame[[draw_spec$prn]][row_order]
    } else {
      NULL
    }
    res <- sondage::balanced_wor(
      pik_sorted,
      aux = aux_sorted,
      strata = strata_sorted,
      spread = spread_sorted,
      method = sondage_method_name(draw_spec$method),
      prn = prn_sorted
    )
  }
  selected_sorted <- res$sample
  if (length(selected_sorted) == 0) {
    handle_empty_selection(draw_spec$method, draw_spec$on_empty %||% "error")
  }

  original_idx <- row_order[selected_sorted]
  result <- frame[original_idx, , drop = FALSE]
  result$.weight <- 1 / pik[original_idx]
  result$.fpc <- fpc_vec[original_idx]
  # Assign certainty explicitly for the stratified cube path.
  result$.certainty <- is_certainty_probability(pik[original_idx])
  result$.sample_id <- seq_len(nrow(result))

  # Record one pool per constrained cube stratum.
  if (identical(trace_mode, "none")) {
    return(list(sample = result, trace = NULL))
  }

  sel_flag <- logical(N)
  sel_flag[original_idx] <- TRUE
  trace_groups <- lapply(seq_along(groups$indices), function(i) {
    idxs <- groups$indices[[i]]
    stratum_key <- groups$keys[[i]]
    perm <- perms[[i]]
    executed <- if (is_null(perm)) idxs else idxs[perm]
    trace_group(
      key = stratum_key,
      keys = frame[idxs[1], strata_vars, drop = FALSE],
      rows = idxs,
      node = trace_pool(
        N = length(idxs),
        n_target = stratum_info$.n_h[[i]],
        chance = pik[executed],
        chance_kind = "inclusion_probability",
        order_kind = if (is_null(perm)) "input" else "control",
        selected = which(sel_flag[executed]),
        perm = perm,
        trace_mode = trace_mode,
        compact = FALSE
      )
    )
  })
  list(
    sample = result,
    trace = trace_split(by = strata_vars, groups = trace_groups)
  )
}

#' Compile bound() markers into sondage linear count constraints
#' @noRd
compile_count_bounds <- function(data, pik, bound_vars, strata = NULL) {
  blocks <- list()
  labels <- character(0)

  for (var in bound_vars) {
    values <- data[[var]]
    levels_seen <- unique(values)
    block <- vapply(
      levels_seen,
      function(level) as.numeric(values == level),
      numeric(length(values))
    )
    if (is_null(dim(block))) {
      block <- matrix(block, ncol = 1L)
    }
    blocks[[length(blocks) + 1L]] <- block
    labels <- c(labels, paste0(var, "=", as.character(levels_seen)))
  }

  B <- do.call(cbind, blocks)
  expected <- as.numeric(crossprod(B, pik))
  tol <- 1e-10 * (1 + abs(expected))
  lower <- floor(expected + tol)
  upper <- ceiling(expected - tol)

  if (!is_null(strata)) {
    strata_levels <- unique(strata)
    strata_B <- vapply(
      strata_levels,
      function(level) as.numeric(strata == level),
      numeric(length(strata))
    )
    if (is_null(dim(strata_B))) {
      strata_B <- matrix(strata_B, ncol = 1L)
    }
    strata_n <- round(as.numeric(crossprod(strata_B, pik)))
    B <- cbind(B, strata_B)
    lower <- c(lower, strata_n)
    upper <- c(upper, strata_n)
    labels <- c(labels, paste0(".stratum=", strata_levels))
  }

  colnames(B) <- labels
  list(B = B, lower = lower, upper = upper)
}

#' Interact pik and cube auxiliaries with stratum indicators for global flight
#' @noRd
interact_strata_cube_aux <- function(pik, aux, strata) {
  levels_seen <- unique(strata)
  H <- length(levels_seen)
  if (H <= 1L) {
    return(aux)
  }
  N <- length(pik)
  indicators <- vapply(
    levels_seen,
    function(lvl) as.numeric(strata == lvl),
    numeric(N)
  )
  if (is_null(dim(indicators))) {
    indicators <- matrix(indicators, ncol = H)
  }
  # Global pik is prepended by sondage, so H - 1 stratum pik columns span H.
  pik_cols <- indicators[, -H, drop = FALSE] * pik
  if (is_null(aux) || ncol(aux) == 0L) {
    return(pik_cols)
  }
  p <- ncol(aux)
  aux_blocks <- lapply(seq_len(p), function(j) {
    indicators * aux[, j]
  })
  do.call(cbind, c(list(pik_cols), aux_blocks))
}

#' Draw a cube sample while treating bound() constraints as hard requirements
#' @noRd
draw_cube_with_bounds <- function(pik, aux, bounds) {
  res <- withCallingHandlers(
    sondage::balanced_wor(pik, aux = aux, bounds = bounds, method = "cube"),
    sondage_warning_bounds_relaxed = function(w) {
      abort_samplyr(
        c(
          "Controlled count bounds could not all be satisfied.",
          "i" = cli_literal(conditionMessage(w)),
          "i" = "Reduce or widen the {.fn bound} constraints."
        ),
        class = "samplyr_error_relaxed_bounds",
        call = NULL
      )
    }
  )
  realized <- colSums(bounds$B[res$sample, , drop = FALSE])
  violated <- realized < bounds$lower | realized > bounds$upper
  if (any(violated)) {
    abort_samplyr(
      "Controlled count bounds were violated during cube landing.",
      class = "samplyr_error_relaxed_bounds",
      call = NULL
    )
  }
  res
}

#' @noRd
stratum_info_from_groups <- function(frame, strata_vars, group_indices) {
  if (length(group_indices) == 0L) {
    out <- frame[0, strata_vars, drop = FALSE]
    out$.N_h <- integer(0)
    return(out)
  }

  first_rows <- first_row_indices_by_group(group_indices)
  out <- frame[first_rows, strata_vars, drop = FALSE]
  out$.N_h <- lengths(group_indices)
  out
}

#' Per-stratum draw settings, keyed as the strata of the frame
#'
#' A table of `frac`, `certainty_size` or `certainty_prop`, and a named
#' `frac`, identify their strata by label. Each is resolved against the
#' strata of `frame` before it is keyed, as an allocation is, so a label of
#' a numeric stratum in either form that R writes matches that stratum. A
#' stratum with no row keeps the setting of a missing row. Two rows that
#' resolve to the same stratum stop with an error, because the choice
#' between them would be arbitrary.
#' @param frame The rows the settings apply to, with `strata_vars`.
#'   Without it, labels are keyed as written.
#' @noRd
prepare_stratum_draw_lookup <- function(
  draw_spec,
  strata_vars,
  frame = NULL,
  call = caller_env()
) {
  lookup <- list(
    frac = NULL,
    frac_named = NULL,
    certainty_size = NULL,
    certainty_prop = NULL,
    take_all = NULL,
    take_all_named = NULL
  )

  keyed <- function(value_col) {
    table <- draw_spec[[value_col]]
    if (!is_null(frame)) {
      table <- resolve_stratum_columns(table, frame, strata_vars, call = call)
    }
    key <- make_group_key(table, strata_vars)
    if (anyDuplicated(key) > 0L) {
      repeated <- format_key_labels(
        table[key %in% key[duplicated(key)], strata_vars, drop = FALSE],
        strata_vars
      )
      message <- c(
        "The data frame {.arg {value_col}} must have one row per stratum.",
        "x" = "Strata with several rows: {format_pool_sample(repeated)}."
      )
      abort_samplyr(
        message,
        class = if (value_col == "frac") {
          "samplyr_error_alloc_duplicate_keys"
        } else {
          "samplyr_error_draw_argument"
        },
        call = call
      )
    }
    setNames(table[[value_col]], key)
  }

  for (value_col in c("frac", "certainty_size", "certainty_prop")) {
    if (is.data.frame(draw_spec[[value_col]])) {
      lookup[[value_col]] <- keyed(value_col)
    }
  }

  frac <- draw_spec$frac
  if (
    !is.data.frame(frac) &&
      length(frac) > 1L &&
      !is_null(names(frac)) &&
      length(strata_vars) == 1L &&
      !is_null(frame)
  ) {
    labels <- resolve_stratum_labels(
      names(frac),
      frame[[strata_vars]],
      strata_vars,
      call = call
    )
    check_allocation_names(setNames(frac, labels), "frac", call = call)
    lookup$frac_named <- setNames(unname(frac), labels)
  }

  # The take-all strata of an `n` of `Inf`, keyed as `frac` is.
  n <- draw_spec$n
  if (is.data.frame(n) && any(n$n %in% Inf)) {
    lookup$take_all <- keyed("n") %in% Inf
    names(lookup$take_all) <- names(keyed("n"))
  } else if (
    !is.data.frame(n) &&
      any(n %in% Inf) &&
      !is_null(names(n)) &&
      length(strata_vars) == 1L &&
      !is_null(frame)
  ) {
    labels <- resolve_stratum_labels(
      names(n),
      frame[[strata_vars]],
      strata_vars,
      call = call
    )
    lookup$take_all_named <- setNames(unname(n) %in% Inf, labels)
  }

  lookup
}

#' Whether a stratum's `n` is `Inf`, which makes it a take-all stratum
#'
#' Read from the lookup when there is one, and otherwise from the labels of
#' a named `n`, as a named `frac` is read.
#' @noRd
stratum_takes_all <- function(draw_spec, keys, stratum_key, lookup) {
  n <- draw_spec$n
  if (!any(unlist(if (is.data.frame(n)) n$n else n) %in% Inf)) {
    return(FALSE)
  }
  if (!is_null(lookup$take_all)) {
    return(isTRUE(lookup_by_key(lookup$take_all, stratum_key)))
  }
  if (!is_null(lookup$take_all_named)) {
    id <- key_value_text(keys[[1]][1])
    return(isTRUE(unname(lookup$take_all_named[id])))
  }
  if (is.data.frame(n) || is_null(names(n))) {
    return(FALSE)
  }
  here <- which(labels_name_strata(names(n), keys[[1]][1]))
  length(here) > 0L && isTRUE(n[[here[1]]] == Inf)
}

#' The rows of a frame in a take-all stratum
#'
#' Every unit of a stratum whose `n` is `Inf` is selected, so its measure of
#' size does not determine any inclusion probability. Read with the resolver
#' used in the draw.
#' @noRd
take_all_rows <- function(frame, strata_vars, draw_spec) {
  rows <- logical(nrow(frame))
  n <- draw_spec$n
  if (
    length(strata_vars) == 0L ||
      nrow(frame) == 0L ||
      !any(unlist(if (is.data.frame(n)) n$n else n) %in% Inf)
  ) {
    return(rows)
  }
  groups <- split_row_indices(frame, strata_vars)
  lookup <- prepare_stratum_draw_lookup(draw_spec, strata_vars, frame)
  for (i in seq_along(groups$indices)) {
    idx <- groups$indices[[i]]
    keys <- frame[idx[1], strata_vars, drop = FALSE]
    if (stratum_takes_all(draw_spec, keys, groups$keys[[i]], lookup)) {
      rows[idx] <- TRUE
    }
  }
  rows
}

#' @noRd
lookup_by_key <- function(lookup_vec, key) {
  if (is_null(lookup_vec) || is_null(key) || length(key) == 0) {
    return(NULL)
  }
  val <- unname(lookup_vec[key])
  if (length(val) == 0 || is.na(val[1])) {
    return(NULL)
  }
  val[1]
}

#' @noRd
resolve_stratum_draw_spec <- function(
  draw_spec,
  keys,
  strata_vars,
  stratum_key = NULL,
  lookup = NULL
) {
  stratum_draw_spec <- draw_spec

  if (is.data.frame(draw_spec$frac)) {
    frac_lookup <- if (is_null(lookup)) NULL else lookup$frac
    frac_val <- lookup_by_key(frac_lookup, stratum_key)
    if (!is_null(frac_val)) {
      stratum_draw_spec$frac <- unname(frac_val)
    }
  } else if (!is_null(draw_spec$frac) && length(draw_spec$frac) > 1) {
    named <- if (is_null(lookup)) NULL else lookup$frac_named
    if (!is_null(named)) {
      # Keyed by the frame's key text, regardless of the scipen setting under
      # which the labels were written.
      stratum_id <- key_value_text(keys[[1]][1])
      frac <- named
    } else {
      frac <- draw_spec$frac
      named_here <- which(labels_name_strata(names(frac), keys[[1]][1]))
      stratum_id <- if (length(named_here)) names(frac)[named_here[1]] else ""
    }
    if (stratum_id %in% names(frac)) {
      stratum_draw_spec$frac <- frac[[stratum_id]]
    }
  }

  if (stratum_takes_all(draw_spec, keys, stratum_key, lookup)) {
    stratum_draw_spec$take_all <- TRUE
  }

  if (is.data.frame(draw_spec$certainty_size)) {
    cert_size_lookup <- if (is_null(lookup)) NULL else lookup$certainty_size
    cert_size_val <- lookup_by_key(cert_size_lookup, stratum_key)
    if (!is_null(cert_size_val)) {
      stratum_draw_spec$certainty_size <- unname(cert_size_val)
    } else {
      stratum_draw_spec$certainty_size <- NULL
    }
  }

  if (is.data.frame(draw_spec$certainty_prop)) {
    cert_prop_lookup <- if (is_null(lookup)) NULL else lookup$certainty_prop
    cert_prop_val <- lookup_by_key(cert_prop_lookup, stratum_key)
    if (!is_null(cert_prop_val)) {
      stratum_draw_spec$certainty_prop <- unname(cert_prop_val)
    } else {
      stratum_draw_spec$certainty_prop <- NULL
    }
  }

  if (identical(draw_spec$certainty_plan$role, "select")) {
    # Kept even when empty, so the certainty invariants stay engaged.
    reg <- draw_spec$certainty_plan$register
    in_stratum <- labels_name_strata(reg$stratum, keys[[1]][1])
    stratum_draw_spec$certainty_ids <- reg$psu_id[in_stratum & reg$certainty]
    if (!is_null(draw_spec$certainty_plan$n_psu_per_zone)) {
      zoned <- in_stratum & !is.na(reg$zone)
      stratum_draw_spec$certainty_zones <- list(
        psu_id = reg$psu_id[zoned],
        zone = reg$zone[zoned],
        variance_stratum = reg$variance_stratum[zoned]
      )
    }
  }

  stratum_draw_spec
}

#' @noRd
sample_unstratified <- function(frame, draw_spec, trace_mode = "full") {
  rlang::local_error_call(caller_env())
  N <- nrow(frame)

  n <- if (!is_null(draw_spec$n)) {
    draw_spec$n
  } else if (!is_null(draw_spec$frac)) {
    frac_pool_size(N, draw_spec$frac, draw_spec)
  } else {
    abort_internal(
      "Cannot determine sample size"
    )
  }

  if (!is_multi_hit_method(draw_spec) && n > N) {
    if (is_random_size_method(draw_spec)) {
      signal_nominal_cap(
        pool_keys = character(0),
        n_capped = 1L,
        n_pools = 1L,
        n_requested = n,
        n_available = N
      )
    } else {
      signal_population_cap(
        pool_keys = character(0),
        n_capped = 1L,
        n_pools = 1L,
        n_requested = n,
        n_actual = N,
        n_available = N
      )
    }
  }

  res <- if (is_simple_srswor_draw(draw_spec) && N > 0L) {
    draw_srswor_compact(
      frame,
      n,
      trace_mode = trace_mode,
      prn = draw_spec$prn
    )
  } else {
    draw_sample(frame, n, draw_spec, trace_mode = trace_mode)
  }
  signal_certainty_selected(frame, character(0), res$sample, draw_spec)
  result <- res$sample
  result$.weight <- 1 / result$.pik
  result$.pik <- NULL
  result$.fpc <- if (is_multi_hit_method(draw_spec)) {
    rep.int(Inf, nrow(result))
  } else {
    rep.int(N, nrow(result))
  }
  result$.sample_id <- seq_len(nrow(result))
  list(sample = result, trace = res$trace)
}

#' The rows of one SRSWOR pool
#'
#' Without PRNs, one `sample.int()` call, which is what
#' `sondage::equal_prob_wor()` makes, so the random stream is the same. With
#' PRNs, sondage takes the `n` units with the smallest values, ties toward
#' the smallest index, in index order. Every SRSWOR draw goes through here.
#' @noRd
srswor_rows <- function(N, n, prn = NULL) {
  if (n == 0L) {
    return(integer(0))
  }
  if (is_null(prn)) {
    return(sample.int(N, n))
  }
  sondage::equal_prob_wor(N, n, method = "srs", prn = prn)$sample
}

#' Simple SRS of an entire frame without a vector of inclusion probabilities
#'
#' Draws through `srswor_rows()`. The inclusion probability remains a scalar
#' unless a full trace records it per unit, which matters on very large frames.
#' The stratified and clustered paths draw SRS the same way.
#' @noRd
draw_srswor_compact <- function(data, n, trace_mode = "full", prn = NULL) {
  N <- nrow(data)
  n_target <- as.double(n)
  n <- min(n, N)
  idx <- srswor_rows(N, n, if (!is_null(prn)) data[[prn]])
  result <- data[idx, , drop = FALSE]
  result$.pik <- rep.int(n / N, length(idx))
  list(
    sample = result,
    trace = trace_pool(
      N = N,
      n_target = n_target,
      chance = if (identical(trace_mode, "full")) rep.int(n / N, N) else n / N,
      chance_kind = "inclusion_probability",
      order_kind = "input",
      selected = idx,
      trace_mode = trace_mode
    )
  )
}

#' Handle zero-selection outcomes for random-size methods
#'
#' When a random-size method produces zero selections, either abort
#' (the default) or accept the empty realization. An empty sample is a
#' valid outcome of a Bernoulli/Poisson design: it contributes zero to
#' Horvitz-Thompson totals, which is what keeps the estimator unbiased
#' over repeated realizations. Redrawing on an empty result would make the
#' weights conditional on the branch reached and bias totals upward.
#' @noRd
handle_empty_selection <- function(method_label, on_empty) {
  header <- "{method_label} sampling produced zero selections."
  switch(
    on_empty,
    error = abort_samplyr(
      c(
        header,
        "i" = "Increase {.arg frac} (or {.arg n}), or use a fixed-size method.",
        "i" = "Set {.code on_empty = \"warn\"} or {.code \"silent\"} to accept an empty sample. It is a valid realization of a random-size design, and estimates over repeated executions remain unbiased."
      ),
      call = NULL,
      class = "samplyr_error_empty_selection"
    ),
    warn = warn_samplyr(
      c(
        header,
        "!" = "Returning an empty sample.",
        "i" = "This is a valid realization of a random-size design, and it contributes zero to Horvitz-Thompson totals.",
        "i" = "Set {.code on_empty = \"error\"} to catch this, or {.code on_empty = \"silent\"} to suppress."
      ),
      class = "samplyr_warning_empty_selection"
    ),
    silent = NULL
  )
  invisible(NULL)
}

#' The order a pool is selected in, as a permutation of its rows
#'
#' `control` sorts a pool before selection, which is what makes systematic
#' and sequential methods implicitly stratified. Selection and every
#' computation that reconstructs it (the frame path of `joint_expectation()`)
#' take the order from here, so they cannot disagree. NULL when the design
#' sets no `control`, meaning the pool's own row order.
#' @noRd
selection_order <- function(data, draw_spec) {
  if (is_null(draw_spec$control)) {
    return(NULL)
  }
  control_order(data, draw_spec$control)
}

#' Stop with an error for a pool whose sample size makes the finalization
#' weight undefined
#'
#' A sample size from `frac`, an allocation or a plan is known only per pool.
#' When the sample size covers the pool, every unit is selected, so the pool
#' has no reserve.
#' @noRd
check_reserve_take <- function(n, N, call = caller_env()) {
  if (n >= 2 || N <= n) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "With {.arg reserve}, the main sample size must be at least 2 in every
       pool that it does not select in full.",
      "x" = "A pool of {N} unit{?s} has a main sample size of {.val {n}}.",
      "i" = "With a main sample size of 1, the weight computed when the sample
             is finalized is 0 / 0 if fieldwork stops at the first unit of the
             list."
    ),
    class = "samplyr_error_draw_argument",
    call = call
  )
}

#' One pool's main sample and its reserve, as a list in release order
#'
#' The list of the main sample plus `reserve` units is drawn by the stage's
#' method, so the inclusion probability is that of the list. A separate
#' permutation, drawn after the selection, gives the release order: its first
#' `n` units form the main sample, and `.reserve` ranks the others from 1.
#' With PRNs the release order follows the PRNs instead, so the main sample
#' is the draw of `n` without a reserve. If the pool contains fewer units than
#' the list, all units in the pool are returned.
#' @noRd
draw_reserve_list <- function(data, n, draw_spec, trace_mode = "full") {
  N <- nrow(data)
  check_reserve_take(n, N)
  list_spec <- draw_spec
  list_spec$reserve <- NULL
  res <- draw_sample(
    data,
    min(n + draw_spec$reserve, N),
    list_spec,
    trace_mode = trace_mode
  )
  m <- nrow(res$sample)
  take <- min(n, m)
  release <- integer(m)
  if (m > 0L && !is_null(draw_spec$prn)) {
    # order() is stable, so ties go to the earlier row, as in the draw.
    release[order(res$sample[[draw_spec$prn]])] <- seq_len(m)
  } else if (m > 0L) {
    release[sample.int(m)] <- seq_len(m)
  }
  res$sample$.reserve <- pmax(release - as.integer(take), 0L)
  if (!is_null(res$trace)) {
    res$trace$n_target <- as.double(n)
    res$trace$n_reserve <- as.integer(m - take)
  }
  res
}

#' @noRd
draw_sample <- function(data, n, draw_spec, trace_mode = "full") {
  rlang::local_error_call(caller_env())
  if (!is_null(draw_spec$reserve)) {
    return(draw_reserve_list(data, n, draw_spec, trace_mode = trace_mode))
  }
  method <- draw_spec$method
  mos <- draw_spec$mos
  N <- nrow(data)
  random_size <- is_random_size_method(draw_spec)
  if (
    random_size && is.numeric(draw_spec$frac) && length(draw_spec$frac) == 1L
  ) {
    draw_spec$frac <- frac_pool_rate(N, draw_spec$frac, draw_spec)
  }
  # Preserve nominal random-size targets before probability capping.
  n_target <- if (
    random_size &&
      is.numeric(draw_spec$frac) &&
      length(draw_spec$frac) == 1L
  ) {
    as.double(N * draw_spec$frac)
  } else {
    as.double(n)
  }

  perm <- selection_order(data, draw_spec)
  order_kind <- "input"
  if (!is_null(perm)) {
    data <- data[perm, , drop = FALSE]
    order_kind <- "control"
  }

  if (!is_multi_hit_method(draw_spec)) {
    n <- min(n, N)
  }

  has_certainty <- !is_null(draw_spec$certainty_size) ||
    !is_null(draw_spec$certainty_prop) ||
    !is_null(draw_spec$certainty_ids)

  if (method %in% pps_methods && !pool_takes_all(draw_spec)) {
    mos_check <- data[[mos]]
    if (sum(mos_check) <= 0) {
      abort_samplyr(
        c(
          "PPS sampling requires a pool with at least one unit of positive
           measure of size.",
          "x" = "The measure of size {.var {mos}} sums to zero in a pool."
        ),
        class = "samplyr_error_mos_zero_sum"
      )
    }
  }

  is_custom <- !is_null(draw_spec$method_type)

  if ((method %in% pps_methods || is_custom) && has_certainty) {
    return(draw_sample_pps_certainty(
      data,
      n,
      draw_spec,
      n_target = n_target,
      order_kind = order_kind,
      perm = perm,
      trace_mode = trace_mode
    ))
  }

  pik <- NULL

  if (is_custom) {
    sondage_name <- sondage_method_name(method)
    prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
    if (draw_spec$method_type == "wr") {
      mos_vals <- data[[mos]]
      pik <- mos_chances(mos_vals, n, draw_spec)$pik
      idx <- sondage::unequal_prob_wr(
        pik,
        method = sondage_name,
        prn = prn_vals
      )$sample
    } else if (is_balanced_type(draw_spec$method_type)) {
      pik <- if (!is_null(mos)) {
        mos_chances(data[[mos]], n, draw_spec)$pik
      } else {
        rep(n / N, N)
      }
      aux_mat <- if (!is_null(draw_spec$aux)) {
        as.matrix(data[, draw_spec$aux, drop = FALSE])
      } else {
        NULL
      }
      spread_mat <- if (!is_null(draw_spec$spread)) {
        as.matrix(data[, draw_spec$spread, drop = FALSE])
      } else {
        NULL
      }
      idx <- sondage::balanced_wor(
        pik,
        aux = aux_mat,
        spread = spread_mat,
        method = sondage_name,
        prn = prn_vals
      )$sample
      if (length(idx) == 0) {
        handle_empty_selection(method, draw_spec$on_empty %||% "error")
      }
    } else {
      mos_vals <- data[[mos]]
      pik <- mos_chances(mos_vals, n, draw_spec)$pik
      idx <- sondage::unequal_prob_wor(
        pik,
        method = sondage_name,
        prn = prn_vals
      )$sample
      if (length(idx) == 0) {
        handle_empty_selection(method, draw_spec$on_empty %||% "error")
      }
    }
  } else {
    switch(
      method,
      srswor = {
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- srswor_rows(N, n, prn_vals)
        pik <- rep(n / N, N)
      },
      srswr = {
        idx <- sondage::equal_prob_wr(N, n)$sample
        pik <- rep(n / N, N)
      },
      systematic = {
        idx <- sondage::equal_prob_wor(N, n, method = "systematic")$sample
        pik <- rep(n / N, N)
      },
      bernoulli = {
        frac <- draw_spec$frac %||% (n / N)
        pik <- rep(frac, N)
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::equal_prob_wor(
          N,
          frac * N,
          method = "bernoulli",
          prn = prn_vals
        )$sample
        if (length(idx) == 0) {
          handle_empty_selection("Bernoulli", draw_spec$on_empty %||% "error")
        }
      },
      pps_poisson = {
        # Clipping is counted before values become exactly one.
        chances <- mos_chances(data[[mos]], n, draw_spec, frac = draw_spec$frac)
        n_clipped <- chances$n_clipped
        pik <- chances$pik
        check_poisson_shortfall(
          pik,
          n_requested = n_target,
          n_reachable = min(n_target, N),
          n_clipped = n_clipped
        )
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::unequal_prob_wor(
          pik,
          method = "poisson",
          prn = prn_vals
        )$sample
        if (length(idx) == 0) {
          handle_empty_selection("PPS Poisson", draw_spec$on_empty %||% "error")
        }
      },
      pps_brewer = ,
      pps_systematic = ,
      pps_cps = ,
      pps_sampford = ,
      pps_sps = ,
      pps_pareto = {
        pik <- mos_chances(data[[mos]], n, draw_spec)$pik
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::unequal_prob_wor(
          pik,
          method = sondage_method_name(method),
          prn = prn_vals
        )$sample
      },
      pps_multinomial = ,
      pps_chromy = ,
      pps_systematic_mr = {
        # Only registered WR methods may declare PRN support.
        pik <- mos_chances(data[[mos]], n, draw_spec)$pik
        idx <- sondage::unequal_prob_wr(
          pik,
          method = sondage_method_name(method)
        )$sample
      },
      lpm2 = ,
      scps = {
        pik <- if (!is_null(mos)) {
          mos_chances(data[[mos]], n, draw_spec)$pik
        } else {
          rep(n / N, N)
        }
        spread_mat <- as.matrix(data[, draw_spec$spread, drop = FALSE])
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::balanced_wor(
          pik,
          spread = spread_mat,
          method = method,
          prn = prn_vals
        )$sample
      },
      cube = {
        pik <- if (!is_null(mos)) {
          mos_chances(data[[mos]], n, draw_spec)$pik
        } else {
          rep(n / N, N)
        }
        aux_mat <- if (!is_null(draw_spec$aux)) {
          as.matrix(data[, draw_spec$aux, drop = FALSE])
        } else {
          NULL
        }
        if (!is_null(draw_spec$bounds)) {
          bounds <- compile_count_bounds(data, pik, draw_spec$bounds)
          idx <- draw_cube_with_bounds(pik, aux_mat, bounds)$sample
        } else {
          idx <- sondage::balanced_wor(pik, aux = aux_mat)$sample
        }
      },
      cube_wr = {
        # Expected hits, which can exceed one.
        pik <- if (!is_null(mos)) {
          mos_chances(data[[mos]], n, draw_spec)$pik
        } else {
          rep(n / N, N)
        }
        aux_mat <- if (!is_null(draw_spec$aux)) {
          as.matrix(data[, draw_spec$aux, drop = FALSE])
        } else {
          NULL
        }
        drawn <- sondage::balanced_wr(pik, aux = aux_mat)
        # The size is a property of the draw, which the method's declaration
        # does not determine.
        if (!isTRUE(drawn$fixed_size) || length(drawn$sample) != n) {
          abort_samplyr(
            "The balanced draw with replacement did not return {n} hit{?s}.",
            class = "samplyr_error_method_failed",
            call = NULL
          )
        }
        idx <- drawn$sample
      },
      abort_samplyr(
        "Unknown sampling method: {.val {method}}",
        class = "samplyr_error_unknown_method"
      )
    )
  }

  if (is_multi_hit_method(draw_spec)) {
    result <- data[idx, , drop = FALSE]
    result$.pik <- pik[idx]
    result$.draw <- seq_along(idx)
  } else {
    result <- data[idx, , drop = FALSE]
    result$.pik <- pik[idx]
  }

  # Expected multi-hit counts are not certainty indicators.
  if (method %in% pps_methods || is_balanced_method(draw_spec) || is_custom) {
    result$.certainty <- if (is_multi_hit_method(draw_spec)) {
      rep.int(FALSE, nrow(result))
    } else {
      is_certainty_probability(result$.pik)
    }
  }

  list(
    sample = result,
    trace = trace_pool(
      N = N,
      n_target = n_target,
      chance = pik,
      chance_kind = if (is_multi_hit_method(draw_spec)) {
        "expected_hits"
      } else {
        "inclusion_probability"
      },
      order_kind = order_kind,
      selected = idx,
      perm = perm,
      trace_mode = trace_mode,
      compact = !is_balanced_method(draw_spec)
    )
  )
}

#' @noRd
draw_sample_pps_certainty <- function(
  data,
  n,
  draw_spec,
  n_target = n,
  order_kind = "input",
  perm = NULL,
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  method <- draw_spec$method
  mos <- draw_spec$mos
  mos_vals <- data[[mos]]
  N <- nrow(data)

  # The Poisson total covers certainties: never round it or reuse frac.
  if (identical(method, "pps_poisson")) {
    n <- min(n_target, N)
    draw_spec$frac <- NULL
  }

  pool <- certainty_pool_rows(draw_spec, data)
  forced_idx <- pool$forced_idx

  cert <- identify_certainty(
    mos_vals = mos_vals,
    n = n,
    certainty_size = draw_spec$certainty_size,
    certainty_prop = draw_spec$certainty_prop,
    forced_idx = forced_idx,
    take_all = pool_takes_all(draw_spec)
  )

  if (cert$n_remaining < 0 && draw_spec$certainty_overflow == "error") {
    threshold_msg <- if (!is_null(draw_spec$certainty_prop)) {
      c(
        "i" = "With {.arg certainty_prop}, units are selected iteratively until",
        " " = "no remaining unit's proportion exceeds the threshold.",
        "i" = "This can cascade when removing large units pushes others above threshold."
      )
    } else {
      NULL
    }

    abort_samplyr(
      c(
        "Certainty selection exceeds target sample size.",
        "x" = "Found {cert$n_certain} certainty unit{?s}, but {.arg n} = {n}.",
        threshold_msg,
        "i" = "Every unit in this sampling pool is certain. Increase {.arg n}, raise the threshold, or use {.code certainty_overflow = \"allow\"} to permit this census above the target."
      ),
      class = "samplyr_error_certainty_overflow"
    )
  }

  multi_hit <- is_multi_hit_method(draw_spec)
  certainty_result <- NULL
  if (cert$n_certain > 0) {
    certainty_result <- data[cert$certainty_idx, , drop = FALSE]
    certainty_result$.pik <- rep(1, cert$n_certain)
    certainty_result$.certainty <- TRUE
    if (multi_hit) {
      # A certainty unit is selected once, with a single hit.
      certainty_result$.draw <- seq_len(cert$n_certain)
    }
  }

  # Use a value of one for certainty and zero for the unselectable remainder.
  chance <- numeric(N)
  chance[cert$certainty_idx] <- 1
  selected <- cert$certainty_idx

  prob_result <- NULL
  n_clipped <- 0L
  if (cert$n_remaining > 0 && length(cert$remaining_idx) > 0) {
    remaining_data <- data[cert$remaining_idx, , drop = FALSE]
    remaining_mos <- mos_vals[cert$remaining_idx]
    # Draws with replacement may outnumber the remaining units.
    n_prob <- if (multi_hit) {
      cert$n_remaining
    } else {
      min(cert$n_remaining, length(cert$remaining_idx))
    }

    # With certainty units selected, an empty remainder is not an empty pool.
    remainder_spec <- draw_spec
    if (length(cert$certainty_idx) > 0) {
      remainder_spec$on_empty <- "silent"
    }
    prob_res <- if (is_null(pool$zone)) {
      draw_pps_method(
        data = remaining_data,
        n = n_prob,
        method = method,
        mos_vals = remaining_mos,
        draw_spec = remainder_spec
      )
    } else {
      draw_pps_zones(
        remaining_data,
        n_prob,
        method,
        remaining_mos,
        remainder_spec,
        zone = pool$zone[cert$remaining_idx],
        m = draw_spec$certainty_plan$n_psu_per_zone
      )
    }
    prob_result <- prob_res$sample
    # Recompute capping after removing explicit certainty units. An expected
    # hit count of one is not certainty.
    prob_result$.certainty <- if (multi_hit) {
      rep.int(FALSE, nrow(prob_result))
    } else {
      is_certainty_probability(prob_result$.pik)
    }
    if (multi_hit) {
      prob_result$.draw <- prob_result$.draw + cert$n_certain
    }
    if (!is_null(forced_idx) && any(prob_result$.certainty)) {
      # The execute() gate rejects any plan whose remainder would be capped.
      abort_internal(
        "Internal error: the remainder draw capped a PSU that the certainty plan classifies as noncertainty."
      )
    }
    chance[cert$remaining_idx] <- prob_res$chance
    selected <- c(selected, cert$remaining_idx[prob_res$selected])
    n_clipped <- prob_res$n_clipped
  }

  # Requested and expected totals include explicit certainty units.
  if (identical(method, "pps_poisson")) {
    check_poisson_shortfall(
      chance,
      n_requested = n_target,
      n_reachable = min(n_target, N),
      n_clipped = n_clipped,
      certainty = TRUE
    )
  }

  trace <- if (identical(trace_mode, "none")) {
    NULL
  } else {
    trace_pool(
      N = N,
      n_target = n_target,
      chance = chance,
      chance_kind = if (is_multi_hit_method(draw_spec)) {
        "expected_hits"
      } else {
        "inclusion_probability"
      },
      order_kind = order_kind,
      selected = selected,
      perm = perm,
      cert_rule = cert$certainty_idx,
      trace_mode = trace_mode,
      compact = !is_balanced_method(draw_spec)
    )
  }

  if (is_null(certainty_result) && is_null(prob_result)) {
    result <- data[integer(0), , drop = FALSE]
    result$.pik <- numeric(0)
    result$.certainty <- logical(0)
    return(list(sample = result, trace = trace))
  }

  if (!is_null(pool$zone) && !is_null(certainty_result)) {
    certainty_result$.zone <- rep(NA_integer_, nrow(certainty_result))
  }
  result <- dplyr::bind_rows(certainty_result, prob_result)
  zones <- draw_spec$certainty_zones
  if (!is_null(zones$variance_stratum) && ".zone" %in% names(result)) {
    result$.variance_stratum <- zones$variance_stratum[match(
      result$.zone,
      zones$zone
    )]
  }
  list(sample = result, trace = trace)
}

#' Draw a zoned remainder: m units from each zone, zone by zone
#'
#' Zones are drawn in increasing zone order, which replay relies on. Each
#' zone is a separate fixed-size draw, so a unit's inclusion probability is
#' `m * N_i / N_zone`
#' and draws in different zones are independent. The result has the shape
#' of `draw_pps_method()`'s, with each sampled unit's zone in `.zone`.
#' @noRd
draw_pps_zones <- function(data, n, method, mos_vals, draw_spec, zone, m) {
  parts <- split(seq_len(nrow(data)), zone)
  if (anyNA(zone) || n != m * length(parts)) {
    abort_internal(
      "Internal error: the zoned remainder does not draw {m} unit{?s} from every zone."
    )
  }
  chance <- numeric(nrow(data))
  selected <- integer(0)
  samples <- vector("list", length(parts))
  n_clipped <- 0L
  for (z in seq_along(parts)) {
    rows <- parts[[z]]
    res <- draw_pps_method(
      data = data[rows, , drop = FALSE],
      n = m,
      method = method,
      mos_vals = mos_vals[rows],
      draw_spec = draw_spec
    )
    res$sample$.zone <- rep(as.integer(names(parts)[z]), nrow(res$sample))
    samples[[z]] <- res$sample
    chance[rows] <- res$chance
    selected <- c(selected, rows[res$selected])
    n_clipped <- n_clipped + res$n_clipped
  }
  list(
    sample = dplyr::bind_rows(samples),
    chance = chance,
    selected = selected,
    n_clipped = n_clipped
  )
}

#' @noRd
draw_pps_method <- function(data, n, method, mos_vals, draw_spec) {
  # Only PPS Poisson clamps computed inclusion probabilities.
  n_clipped <- 0L

  if (!pool_takes_all(draw_spec) && sum(mos_vals) <= 0) {
    abort_samplyr(
      c(
        "PPS sampling requires at least one unit of positive measure of size
         outside the certainty units of a pool.",
        "x" = "The measures of size of the units not selected with certainty
               sum to zero."
      ),
      call = NULL,
      class = "samplyr_error_mos_zero_sum"
    )
  }

  is_custom <- !is_null(draw_spec$method_type)

  if (is_custom) {
    sondage_name <- sondage_method_name(method)
    prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
    if (draw_spec$method_type == "wr") {
      pik <- mos_chances(mos_vals, n, draw_spec)$pik
      idx <- sondage::unequal_prob_wr(
        pik,
        method = sondage_name,
        prn = prn_vals
      )$sample
    } else {
      pik <- mos_chances(mos_vals, n, draw_spec)$pik
      idx <- sondage::unequal_prob_wor(
        pik,
        method = sondage_name,
        prn = prn_vals
      )$sample
      if (length(idx) == 0) {
        handle_empty_selection(method, draw_spec$on_empty %||% "error")
      }
    }
  } else {
    switch(
      method,
      pps_poisson = {
        chances <- mos_chances(mos_vals, n, draw_spec, frac = draw_spec$frac)
        n_clipped <- chances$n_clipped
        pik <- chances$pik
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::unequal_prob_wor(
          pik,
          method = "poisson",
          prn = prn_vals
        )$sample
        if (length(idx) == 0) {
          handle_empty_selection("PPS Poisson", draw_spec$on_empty %||% "error")
        }
      },
      pps_brewer = ,
      pps_systematic = ,
      pps_cps = ,
      pps_sampford = ,
      pps_sps = ,
      pps_pareto = {
        pik <- mos_chances(mos_vals, n, draw_spec)$pik
        prn_vals <- if (!is_null(draw_spec$prn)) data[[draw_spec$prn]] else NULL
        idx <- sondage::unequal_prob_wor(
          pik,
          method = sondage_method_name(method),
          prn = prn_vals
        )$sample
      },
      pps_multinomial = ,
      pps_chromy = ,
      pps_systematic_mr = {
        # Built-in WR methods do not accept PRN.
        pik <- mos_chances(mos_vals, n, draw_spec)$pik
        idx <- sondage::unequal_prob_wr(
          pik,
          method = sondage_method_name(method)
        )$sample
      }
    )
  }

  if (is_multi_hit_method(draw_spec)) {
    result <- data[idx, , drop = FALSE]
    result$.pik <- pik[idx]
    result$.draw <- seq_along(idx)
  } else {
    result <- data[idx, , drop = FALSE]
    result$.pik <- pik[idx]
  }
  # Exclude explicit certainty units from the clipping count.
  list(
    sample = result,
    chance = pik,
    selected = idx,
    n_clipped = n_clipped
  )
}

#' @noRd
identify_certainty <- function(
  mos_vals,
  n,
  certainty_size = NULL,
  certainty_prop = NULL,
  forced_idx = NULL,
  take_all = FALSE
) {
  rlang::local_error_call(caller_env())
  N <- length(mos_vals)
  # The size of a take-all pool is not read, so a missing size counts as zero.
  if (take_all) {
    mos_vals[is.na(mos_vals)] <- 0
  }
  certainty_idx <- integer(0)

  if (!is_null(certainty_size)) {
    certainty_idx <- which(mos_vals >= certainty_size)
  } else if (!is_null(certainty_prop)) {
    remaining <- seq_len(N)
    repeat {
      if (length(remaining) == 0) {
        break
      }
      mos_remaining <- mos_vals[remaining]
      total_mos <- sum(mos_remaining)
      if (total_mos <= 0) {
        break
      }

      props <- mos_shares(mos_remaining, total_mos)
      above_threshold <- props >= certainty_prop
      if (!any(above_threshold)) {
        break
      }

      new_certain <- remaining[above_threshold]
      certainty_idx <- c(certainty_idx, new_certain)
      remaining <- setdiff(remaining, new_certain)
    }
  }

  if (!is_null(forced_idx) && length(forced_idx) > 0) {
    # A stored classification adds to the threshold rules, never removes.
    certainty_idx <- sort(unique(c(certainty_idx, as.integer(forced_idx))))
  }

  n_certain <- length(certainty_idx)
  n_remaining <- n - n_certain
  remaining_idx <- setdiff(seq_len(N), certainty_idx)

  if (
    length(n_remaining) == 1L &&
      n_remaining <= 0 &&
      length(remaining_idx) > 0L &&
      n_certain > 0L
  ) {
    abort_samplyr(
      c(
        "Certainty selection exhausts the target sample size and gives the remainder zero inclusion probability.",
        "x" = "Found {n_certain} certainty unit{?s} for {.arg n} = {n}, leaving {length(remaining_idx)} unit{?s} unselectable.",
        "i" = "Increase {.arg n} or raise the certainty threshold. {.code certainty_overflow = \"allow\"} only permits an all-certainty census when the target is exhausted."
      ),
      class = "samplyr_error_certainty_zero_probability"
    )
  }

  list(
    certainty_idx = certainty_idx,
    remaining_idx = remaining_idx,
    n_certain = n_certain,
    n_remaining = n_remaining
  )
}
