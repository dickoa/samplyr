#' Put values within floating-point noise of an integer on that integer
#'
#' `100 * 0.07` is 7.000000000000001, and a bare `ceiling()` makes it 8.
#' Every rounding of a computed size goes through here first, so the size
#' drawn is the one the arithmetic meant.
#' @noRd
snap_integer <- function(x) {
  nearest <- round(x)
  close <- which(abs(x - nearest) <= 1e-9 * pmax(1, abs(x)))
  x[close] <- nearest[close]
  x
}

#' @noRd
round_sample_size <- function(x, round_method = "up") {
  result <- switch(
    round_method,
    up = ceiling(snap_integer(x)),
    down = floor(snap_integer(x)),
    # Half up, as documented: round() is half to even.
    nearest = floor(snap_integer(x + 0.5))
  )
  pmax(as.integer(result), 1L)
}

#' Size of one `frac` pool, bounded by `min_n` and `max_n`
#'
#' The rule of SPSS CSPLAN (`RATE` with `MINSIZE`/`MAXSIZE`) and SAS
#' SURVEYSELECT (`SAMPRATE=` with `NMIN=`/`NMAX=`): the sample size of each pool
#' is its rounded `N * frac`, raised to `min_n` and capped at `max_n`, with no
#' fixed total and no units moved between pools. Without replacement a `min_n`
#' above the pool makes it a census. A random-size method, built in or
#' registered with `fixed_size = FALSE`, keeps its expected size `N * frac`
#' unrounded, and the bounds apply to that expectation. `alloc` rejects `frac`,
#' so these bounds never apply to an allocation.
#' @noRd
frac_pool_size <- function(
  N,
  frac,
  draw_spec,
  rounded = !is_random_size_method(draw_spec)
) {
  n <- N * frac
  if (rounded) {
    n <- round_sample_size(n, draw_spec$round %||% "up")
  }
  if (is_null(draw_spec$min_n) && is_null(draw_spec$max_n)) {
    return(n)
  }
  if (!is_null(draw_spec$min_n)) {
    n <- pmax(n, draw_spec$min_n)
  }
  if (!is_null(draw_spec$max_n)) {
    n <- pmin(n, draw_spec$max_n)
  }
  if (!is_multi_hit_method(draw_spec)) {
    n <- pmin(n, N)
  }
  if (rounded) as.integer(n) else n
}

#' Selection rate of a random-size `frac` pool after `min_n` and `max_n`
#' @noRd
frac_pool_rate <- function(N, frac, draw_spec) {
  if (is_null(draw_spec$min_n) && is_null(draw_spec$max_n)) {
    return(frac)
  }
  frac_pool_size(N, frac, draw_spec, rounded = FALSE) / N
}

#' Bounded largest-remainder rounding (Hare-Niemeyer with bounds)
#'
#' Rounds real-valued allocations to integers that sum to n while respecting
#' per-stratum bounds. Uses priority scoring: strata furthest below their
#' target get +1 first, minimizing total deviation from the ideal allocation.
#' Multiple passes handle cases where bounds clamping creates a shortfall
#' exceeding the number of eligible strata in a single round.
#'
#' Equal scores go to the stratum with the larger current size, then to the
#' first in stratum order. The `tied` attribute marks the strata whose size
#' that order decided: those whose score equals the last one served when a
#' stratum with the same score was left out.
#'
#' @noRd
round_preserve_total_bounded <- function(x, n, min_vals, max_vals) {
  lo <- as.integer(ceiling(snap_integer(min_vals)))
  hi <- as.integer(floor(snap_integer(max_vals)))

  # Start from bounded floors.
  a <- pmax(as.integer(floor(snap_integer(x))), lo)
  a <- pmin(a, hi)
  shortfall <- n - sum(a)
  tied <- rep(FALSE, length(x))

  # Remainders within rounding noise of each other are equal, so the
  # larger target decides between them, as documented.
  level_groups <- function(scores) {
    group <- integer(length(scores))
    head <- Inf
    current <- 0L
    for (i in order(scores, decreasing = TRUE, method = "radix")) {
      if (
        head - scores[[i]] >
          sqrt(.Machine$double.eps) * max(1, abs(scores[[i]]))
      ) {
        current <- current + 1L
        head <- scores[[i]]
      }
      group[[i]] <- current
    }
    -group
  }

  # Strata level with the last one served, when one of them was left out.
  split_tie <- function(eligible, scores, ord, k) {
    if (length(ord) <= k) {
      return(tied)
    }
    last <- scores[[ord[[k]]]]
    level <- abs(scores - last) <= sqrt(.Machine$double.eps) * max(1, abs(last))
    if (level[[ord[[k + 1L]]]]) {
      tied[eligible[level]] <- TRUE
    }
    tied
  }

  # Increment strata furthest below target.
  while (shortfall > 0L) {
    eligible <- which(a < hi)
    if (length(eligible) == 0L) {
      break
    }
    scores <- (x - a)[eligible]
    k <- min(shortfall, length(eligible))
    ord <- order(
      level_groups(scores),
      a[eligible],
      decreasing = TRUE,
      method = "radix"
    )
    tied <- split_tie(eligible, scores, ord, k)
    top <- eligible[ord[seq_len(k)]]
    a[top] <- a[top] + 1L
    shortfall <- n - sum(a)
  }

  while (shortfall < 0L) {
    eligible <- which(a > lo)
    if (length(eligible) == 0L) {
      break
    }
    scores <- (a - x)[eligible]
    k <- min(-shortfall, length(eligible))
    ord <- order(
      level_groups(scores),
      a[eligible],
      decreasing = TRUE,
      method = "radix"
    )
    tied <- split_tie(eligible, scores, ord, k)
    top <- eligible[ord[seq_len(k)]]
    a[top] <- a[top] - 1L
    shortfall <- n - sum(a)
  }

  attr(a, "tied") <- tied
  a
}

#' Bounded allocation that preserves the method's factors
#'
#' Solves `n_h = clamp(lambda * factor_h, lower_h, upper_h)` for the scale
#' that reaches the total, then integerizes while preserving the total. With
#' `report_tie`, the result keeps the `tied` attribute of the rounding.
#'
#' The clamped total is piecewise linear in `lambda`, with a breakpoint where
#' each stratum moves off its lower bound and where it reaches its upper bound.
#' The breakpoints are found in logs, so a ratio of factors beyond the range of
#' a double still orders them. A binary search over them finds the segment that
#' contains the total, which is solved in closed form.
#'
#' @noRd
allocate_bounded <- function(factors, total, lower, upper, report_tie = FALSE) {
  f <- factors
  f[!is.finite(f) | f < 0] <- 0

  solve_clamped <- function(f, total, lo, hi) {
    positive <- f > 0
    if (sum(lo) >= total || !any(positive)) {
      return(lo)
    }
    log_f <- rep(-Inf, length(f))
    log_f[positive] <- log(f[positive])
    # A stratum rises from its lower bound at `rise` and stops at `stop`.
    rise <- ifelse(positive, log(lo) - log_f, Inf)
    stop <- ifelse(positive, log(hi) - log_f, Inf)
    at_point <- function(t) pmin(pmax(exp(t + log_f), lo), hi)

    points <- sort(unique(c(rise, stop)))
    points <- points[is.finite(points)]
    # The total never decreases along the points, so the points it does not
    # exceed form a prefix, and `t` is the last of them.
    left <- 0L
    right <- length(points) + 1L
    while (right - left > 1L) {
      mid <- left + (right - left) %/% 2L
      if (sum(at_point(points[[mid]])) <= total) {
        left <- mid
      } else {
        right <- mid
      }
    }
    t <- if (left > 0L) points[[left]] else -Inf

    # Strata between their breakpoints share the remainder of the total.
    free <- rise <= t & stop > t
    alloc <- ifelse(stop <= t, hi, lo)
    if (any(free)) {
      rest <- total - sum(alloc[!free])
      share <- exp(log_f[free] - max(log_f[free]))
      alloc[free] <- rest * share / sum(share)
    }
    pmin(pmax(alloc, lo), hi)
  }

  alloc <- solve_clamped(f, total, lower, upper)

  # Level the zero-factor strata once the positive factors saturate.
  if (total - sum(alloc) > sqrt(.Machine$double.eps)) {
    has_room <- upper > alloc
    if (any(has_room)) {
      alloc <- solve_clamped(as.numeric(has_room), total, alloc, upper)
    }
  }

  n_h <- round_preserve_total_bounded(alloc, total, lower, upper)

  lo_int <- as.integer(ceiling(snap_integer(lower)))
  hi_int <- as.integer(floor(snap_integer(upper)))
  if (
    abs(sum(n_h) - total) > 0.5 ||
      any(n_h < lo_int) ||
      any(n_h > hi_int)
  ) {
    abort_internal(
      c(
        "Internal error: bounded allocation did not satisfy its contract.",
        "i" = "Requested {total}, allocated {sum(n_h)}.",
        "i" = "Bounds [{min(lo_int)}, {max(hi_int)}], got
               [{min(n_h)}, {max(n_h)}]."
      )
    )
  }
  if (!report_tie) {
    attr(n_h, "tied") <- NULL
  }
  n_h
}

## Every class join_aux_to_strata() builds from class_prefix, spelled out
## because the taxonomy scan cannot see through a paste0() with a variable part.
join_aux_to_strata_classes <- c(
  "samplyr_error_alloc_missing_columns",
  "samplyr_error_alloc_missing_value_column",
  "samplyr_error_alloc_missing_key_values",
  "samplyr_error_alloc_duplicate_keys",
  "samplyr_error_alloc_missing_coverage",
  "samplyr_error_aux_missing_columns",
  "samplyr_error_aux_missing_value_column",
  "samplyr_error_aux_missing_key_values",
  "samplyr_error_aux_duplicate_keys",
  "samplyr_error_aux_missing_coverage"
)

#' @noRd
join_aux_to_strata <- function(
  stratum_info,
  aux_df,
  key_vars,
  arg_name,
  value_col,
  coverage_msg = NULL,
  missing_label = value_col,
  call = rlang::caller_env()
) {
  class_prefix <- if (arg_name %in% c("n", "frac")) "alloc" else "aux"

  # Validate auxiliary tables restored from design files.
  if (!is.data.frame(aux_df)) {
    abort_samplyr(
      "{.arg {arg_name}} must be a data frame or a named numeric vector",
      class = "samplyr_error_aux_invalid_input_type",
      call = call
    )
  }

  missing_vars <- setdiff(key_vars, names(aux_df))
  if (length(missing_vars) > 0) {
    abort_samplyr(
      c(
        "{.arg {arg_name}} must contain every stratification variable.",
        "x" = "Missing column{?s}: {.val {missing_vars}}."
      ),
      class = paste0("samplyr_error_", class_prefix, "_missing_columns"),
      call = call
    )
  }

  if (!value_col %in% names(aux_df)) {
    abort_samplyr(
      "{.arg {arg_name}} must contain a {.val {value_col}} column.",
      class = paste0("samplyr_error_", class_prefix, "_missing_value_column"),
      call = call
    )
  }

  # Labels of a numeric stratum may use either spelling R writes for it.
  aux_df <- resolve_stratum_columns(aux_df, stratum_info, key_vars, call = call)
  key_df <- aux_df[, key_vars, drop = FALSE]
  if (anyNA(key_df)) {
    missing_key_cols <- key_vars[vapply(key_df, anyNA, logical(1))]
    abort_samplyr(
      c(
        "The stratification columns of {.arg {arg_name}} must not contain missing values.",
        "x" = "Columns with missing values: {.val {missing_key_cols}}."
      ),
      class = paste0("samplyr_error_", class_prefix, "_missing_key_values"),
      call = call
    )
  }

  dup_keys <- find_duplicate_key_rows(aux_df, key_vars)
  if (nrow(dup_keys) > 0) {
    dup_labels <- format_key_labels(dup_keys, key_vars)
    dup_msg <- if (arg_name %in% c("n", "frac")) {
      "The data frame {.arg {arg_name}} must have one row per stratum."
    } else {
      "{.arg {arg_name}} must have one row per stratum."
    }
    abort_samplyr(
      c(
        dup_msg,
        "x" = "Strata with several rows: {format_pool_sample(dup_labels)}."
      ),
      class = paste0("samplyr_error_", class_prefix, "_duplicate_keys"),
      call = call
    )
  }

  # One row per stratum, so a key cannot match two of them.
  stratum_keys <- make_group_key(stratum_info, key_vars)
  if (anyDuplicated(stratum_keys) > 0) {
    abort_internal(
      "Internal error: two strata share a key when {.arg {arg_name}} is
       matched to them."
    )
  }

  aux_keys <- make_group_key(aux_df, key_vars)
  match_idx <- match(stratum_keys, aux_keys)

  missing_mask <- is.na(match_idx)
  if (any(missing_mask)) {
    missing_keys <- unique(stratum_info[missing_mask, key_vars, drop = FALSE])
    missing_labels <- format_key_labels(missing_keys, key_vars)
    if (is_null(coverage_msg)) {
      coverage_msg <- paste0(
        "{.arg ",
        arg_name,
        "} must give a value for every stratum of the frame."
      )
    }
    abort_samplyr(
      c(
        coverage_msg,
        "x" = "No {missing_label} for: {format_pool_sample(missing_labels)}.",
        if (class_prefix == "alloc") take_none_hint(arg_name)
      ),
      class = paste0("samplyr_error_", class_prefix, "_missing_coverage"),
      call = call
    )
  }

  joined <- stratum_info
  joined[[value_col]] <- aux_df[[value_col]][match_idx]

  joined
}

#' Stratum sample sizes, regardless of the order of the strata
#'
#' Largest-remainder rounding gives a tied extra unit to the first stratum
#' it meets. Strata are listed in frame order at selection, in frame order
#' within each parent in the digest, and sorted in the frame path of
#' `joint_expectation()`, so
#' the allocation is computed in the radix order of the stratum labels and
#' returned in the caller's order. Every path then gets the same `n_h`, and
#' so does a permuted frame. Factors sort by label, not by level, so
#' reordering the levels changes nothing either.
#' @noRd
calculate_stratum_sizes <- function(
  stratum_info,
  strata_spec,
  draw_spec,
  signal = FALSE
) {
  rlang::local_error_call(caller_env())
  labels <- lapply(strata_spec$vars, function(v) {
    x <- stratum_info[[v]]
    utf8_sort_key(if (is.factor(x)) as.character(x) else x)
  })
  ord <- if (length(labels) == 0L) {
    seq_len(nrow(stratum_info))
  } else {
    do.call(order, c(labels, list(na.last = TRUE, method = "radix")))
  }
  out <- allocate_strata(
    stratum_info[ord, , drop = FALSE],
    strata_spec,
    draw_spec,
    signal
  )
  moved <- attr(out, "n_moved")
  tied <- attr(out, "tied")
  out <- out[order(ord), , drop = FALSE]
  attr(out, "n_moved") <- moved
  attr(out, "tied") <- tied[order(ord)]
  out
}

#' A take-all stratum of a size table, `Inf`, gets its count in the frame
#' @noRd
take_all_count <- function(n, N_h) {
  whole <- !is.na(n) & n == Inf
  n[whole] <- N_h[whole]
  unname(n)
}

#' @noRd
allocate_strata <- function(
  stratum_info,
  strata_spec,
  draw_spec,
  signal = FALSE
) {
  rlang::local_error_call(caller_env())
  alloc <- strata_spec$alloc
  # A design file restores the spec without stratify_by()'s checks.
  check_alloc_inputs_used(
    alloc,
    strata_spec[c("variance", "cost", "cv", "importance", "power")],
    call = NULL
  )
  n_total <- draw_spec$n
  frac <- draw_spec$frac
  min_n <- draw_spec$min_n
  max_n <- draw_spec$max_n

  H <- nrow(stratum_info)
  # Units an allocation method moved past saturated strata, NA without one.
  n_moved <- NA_real_
  # Strata whose size the order of the strata decided, NA without a method.
  tied <- rep(NA, H)

  validate_target <- function(target, alloc_name, hint = NULL) {
    if (length(target) != H || any(!is.finite(target))) {
      abort_samplyr(
        c(
          "The targets of the {.val {alloc_name}} allocation must be finite.",
          "x" = "The computed targets contain NA, NaN or infinite values.",
          if (!is_null(hint)) c("i" = hint)
        ),
        class = "samplyr_error_alloc_target_non_finite"
      )
    }
  }

  # Retain unscaled factors for bounded redistribution.
  finalize_allocation <- function(factors, n_total, N_h, alloc_name) {
    validate_target(n_total * factors / sum(factors), alloc_name)

    # Bound WOR by population and WR by the integer target.
    wr <- is_multi_hit_method(draw_spec)
    # Random-size bounds cap the target, not its realization.
    random_size <- is_random_size_method(draw_spec)
    structural_max <- if (wr) rep(n_total, H) else N_h
    upper <- if (is_null(max_n)) {
      structural_max
    } else {
      pmin(rep(max_n, H), structural_max)
    }
    lower <- rep(min_n %||% 0, H)
    # The total must not cap a multi-hit minimum it has to satisfy.
    if (!wr) {
      lower <- pmin(lower, upper)
    }

    if (sum(lower) > n_total) {
      abort_samplyr(
        c(
          "The total sample size must be at least the sum of the minimum sizes.",
          "x" = "The minimum sizes sum to {sum(lower)}, and {.arg n} is {n_total}.",
          "i" = "Increase {.arg n}, or decrease {.arg min_n}."
        ),
        class = "samplyr_error_alloc_min_infeasible",
        call = NULL
      )
    }

    # `max_n` conflicts only when narrower than the population cap.
    max_narrows <- !is_null(max_n) && any(upper < structural_max)

    # This branch caps targets and does not itself declare a census.
    population_limited <- FALSE
    if (sum(upper) < n_total) {
      if (!wr && !max_narrows) {
        population_limited <- TRUE
        requested <- n_total
        available <- sum(upper)
        # Report all strata because each reaches its bound here.
        if (signal) {
          keys <- format_key_labels(
            stratum_info,
            strata_label_vars(strata_spec)
          )
          if (random_size) {
            signal_nominal_cap(
              pool_keys = keys,
              n_capped = H,
              n_pools = H,
              n_requested = requested,
              n_available = available
            )
          } else {
            signal_population_cap(
              pool_keys = keys,
              n_capped = H,
              n_pools = H,
              n_requested = requested,
              n_actual = available,
              n_available = sum(structural_max)
            )
          }
        }
        n_total <- sum(upper)
      } else {
        abort_samplyr(
          c(
            "The total sample size must not exceed the sum of the maximum sizes.",
            "x" = "The maximum sizes sum to {sum(upper)}, and {.arg n} is {n_total}.",
            "i" = "Decrease {.arg n}, or increase {.arg max_n}."
          ),
          class = "samplyr_error_alloc_max_infeasible",
          call = NULL
        )
      }
    }

    n_h <- allocate_bounded(factors, n_total, lower, upper, report_tie = TRUE)
    tied <<- attr(n_h, "tied")
    attr(n_h, "tied") <- NULL

    n_moved <<- 0
    # Report redistribution once when population bounds change the named rule.
    if (!wr && !population_limited) {
      # Re-solve without population bounds to assess redistribution.
      relaxed_upper <- if (is_null(max_n)) {
        rep(n_total, H)
      } else {
        pmin(rep(max_n, H), n_total)
      }
      unbounded <- allocate_bounded(factors, n_total, lower, relaxed_upper)
      # Only a stratum at its bound was capped. Rounding can move a unit off
      # another stratum, which the bound did not cause.
      capped <- unbounded > n_h & n_h >= upper
      n_moved <<- sum(unbounded[capped] - n_h[capped])
      if (signal && any(capped)) {
        moved <- n_moved
        labels <- format_key_labels(
          stratum_info[capped, , drop = FALSE],
          strata_label_vars(strata_spec)
        )
        # Let `execute()` report redistribution once per stage.
        signal_selection_event(
          "allocation_cap",
          pool_keys = labels,
          n_capped = sum(capped),
          n_pools = H,
          n_moved = moved
        )
      }
    }

    n_h
  }

  strata_ids <- if (length(strata_spec$vars) == 1) {
    stratum_info[[strata_spec$vars]]
  } else {
    NULL
  }

  n_is_df <- is.data.frame(n_total)
  frac_is_df <- is.data.frame(frac)
  # With a random-size method, n is an expected size, which may be fractional.
  expected_size <- is_null(alloc) && is_random_size_method(draw_spec)

  stratum_info$.n_h <- if (n_is_df) {
    stratum_info <- join_aux_to_strata(
      stratum_info = stratum_info,
      aux_df = n_total,
      key_vars = strata_spec$vars,
      arg_name = "n",
      value_col = "n",
      coverage_msg = "The data frame {.arg n} must give a value for every stratum of the frame.",
      missing_label = "allocation"
    )

    n_values <- take_all_count(stratum_info$n, stratum_info$.N_h)
    if (!is_finite_numeric(n_values)) {
      abort_samplyr(
        "The values of {.arg n} must be finite numbers.",
        class = "samplyr_error_alloc_n_non_finite"
      )
    }
    if (any(n_values <= 0)) {
      abort_samplyr(
        c(
          "The values of {.arg n} must be positive.",
          take_none_hint("n", n_values)
        ),
        class = "samplyr_error_alloc_n_bounds"
      )
    }
    if (expected_size) {
      as.double(n_values)
    } else {
      if (!is_integerish_numeric(n_values)) {
        abort_samplyr(
          "The values of {.arg n} must be whole numbers.",
          class = "samplyr_error_alloc_n_integer"
        )
      }
      as.integer(round(n_values))
    }
  } else if (frac_is_df) {
    stratum_info <- join_aux_to_strata(
      stratum_info = stratum_info,
      aux_df = frac,
      key_vars = strata_spec$vars,
      arg_name = "frac",
      value_col = "frac",
      coverage_msg = "The data frame {.arg frac} must give a value for every stratum of the frame.",
      missing_label = "allocation"
    )

    frac_values <- stratum_info$frac
    if (!is_finite_numeric(frac_values)) {
      abort_samplyr(
        "The values of {.arg frac} must be finite numbers.",
        class = "samplyr_error_alloc_frac_non_finite"
      )
    }
    if (any(frac_values <= 0)) {
      abort_samplyr(
        c(
          "The values of {.arg frac} must be positive.",
          take_none_hint("frac", frac_values)
        ),
        class = "samplyr_error_alloc_frac_bounds"
      )
    }
    if (is_wor_method(draw_spec) && any(frac_values > 1)) {
      abort_samplyr(
        "{.arg frac} must not exceed 1 with a method without replacement.",
        class = "samplyr_error_alloc_frac_wor_bounds"
      )
    }

    frac_pool_size(stratum_info$.N_h, frac_values, draw_spec)
  } else if (is_null(alloc)) {
    if (!is_null(n_total)) {
      if (!is_null(names(n_total))) {
        if (is_null(strata_ids)) {
          abort_samplyr(
            c(
              "A named {.arg n} requires a single stratification variable.",
              "i" = "Give {.arg n} as a data frame with the columns {.val {c(strata_spec$vars, \"n\")}}."
            ),
            class = "samplyr_error_alloc_invalid_input_type",
            call = NULL
          )
        }
        names(n_total) <- resolve_stratum_labels(
          names(n_total),
          strata_ids,
          strata_spec$vars,
          call = NULL
        )
        check_allocation_names(n_total, "n", call = NULL)
        matched <- n_total[key_value_text(strata_ids)]
        if (anyNA(matched)) {
          missing <- strata_ids[is.na(matched)]
          abort_samplyr(
            c(
              "A named {.arg n} must give a value for every stratum of the frame.",
              "x" = "No allocation for: {format_pool_sample(missing)}.",
              take_none_hint("n")
            ),
            class = "samplyr_error_alloc_missing_coverage",
            call = NULL
          )
        }
        matched <- take_all_count(matched, stratum_info$.N_h)
        if (expected_size) as.double(matched) else as.integer(matched)
      } else {
        rep(n_total, H)
      }
    } else if (!is_null(frac)) {
      if (!is_null(names(frac))) {
        if (is_null(strata_ids)) {
          abort_samplyr(
            c(
              "A named {.arg frac} requires a single stratification variable.",
              "i" = "Give {.arg frac} as a data frame with the columns {.val {c(strata_spec$vars, \"frac\")}}."
            ),
            class = "samplyr_error_alloc_invalid_input_type",
            call = NULL
          )
        }
        names(frac) <- resolve_stratum_labels(
          names(frac),
          strata_ids,
          strata_spec$vars,
          call = NULL
        )
        check_allocation_names(frac, "frac", call = NULL)
        frac_matched <- frac[key_value_text(strata_ids)]
        if (anyNA(frac_matched)) {
          missing <- strata_ids[is.na(frac_matched)]
          abort_samplyr(
            c(
              "A named {.arg frac} must give a value for every stratum of the frame.",
              "x" = "No allocation for: {format_pool_sample(missing)}.",
              take_none_hint("frac")
            ),
            class = "samplyr_error_alloc_missing_coverage",
            call = NULL
          )
        }
        frac_pool_size(stratum_info$.N_h, frac_matched, draw_spec)
      } else {
        frac_pool_size(stratum_info$.N_h, frac, draw_spec)
      }
    } else {
      abort_internal(
        "Cannot determine stratum sample sizes"
      )
    }
  } else {
    switch(
      alloc,
      equal = {
        finalize_allocation(rep(1, H), n_total, stratum_info$.N_h, alloc)
      },
      proportional = {
        size <- stratum_info$.N_h
        if (!is_null(strata_spec$importance)) {
          stratum_info <- join_aux_to_strata(
            stratum_info = stratum_info,
            aux_df = strata_spec$importance,
            key_vars = strata_spec$vars,
            arg_name = "importance",
            value_col = "importance"
          )
          # Positive by validate_stratify_args(), rerun on a stored spec.
          size <- stratum_info$importance
        }
        finalize_allocation(size, n_total, stratum_info$.N_h, alloc)
      },
      power = {
        cv_df <- strata_spec$cv
        importance_df <- strata_spec$importance
        q <- strata_spec$power %||% 0.5

        if (
          !is.numeric(q) || length(q) != 1 || !is.finite(q) || q < 0 || q > 1
        ) {
          abort_samplyr(
            "{.arg power} must be a single finite number between 0 and 1.",
            class = "samplyr_error_alloc_power_bounds"
          )
        }

        stratum_info <- join_aux_to_strata(
          stratum_info = stratum_info,
          aux_df = cv_df,
          key_vars = strata_spec$vars,
          arg_name = "cv",
          value_col = "cv"
        )
        stratum_info <- join_aux_to_strata(
          stratum_info = stratum_info,
          aux_df = importance_df,
          key_vars = strata_spec$vars,
          arg_name = "importance",
          value_col = "importance"
        )

        if (any(stratum_info$cv <= 0)) {
          abort_samplyr(
            "The values of {.arg cv} must be positive.",
            class = "samplyr_error_aux_cv_bounds"
          )
        }
        if (any(stratum_info$importance <= 0)) {
          abort_samplyr(
            "The values of {.arg importance} must be positive.",
            class = "samplyr_error_aux_importance_bounds"
          )
        }

        stratum_info$.factor <- stratum_info$cv * (stratum_info$importance^q)
        total_factor <- sum(stratum_info$.factor)
        if (!is.finite(total_factor) || total_factor <= 0) {
          abort_samplyr(
            c(
              "The factors {.code cv * importance^power} of the {.val power} allocation, and their sum, must be finite and positive.",
              "i" = "The products or their sum can exceed the numeric range. Rescale {.arg cv} or {.arg importance} by a common factor, which does not change the allocation."
            ),
            class = "samplyr_error_alloc_target_non_finite"
          )
        }
        finalize_allocation(
          stratum_info$.factor,
          n_total,
          stratum_info$.N_h,
          alloc
        )
      },
      neyman = {
        var_df <- strata_spec[["variance"]]
        stratum_info <- join_aux_to_strata(
          stratum_info = stratum_info,
          aux_df = var_df,
          key_vars = strata_spec$vars,
          arg_name = "variance",
          value_col = "var"
        )
        if (any(stratum_info$var < 0)) {
          abort_samplyr(
            "The values of {.arg variance} must be nonnegative.",
            class = "samplyr_error_aux_variance_bounds"
          )
        }

        stratum_info$.factor <- stratum_info$.N_h * sqrt(stratum_info$var)
        total_factor <- sum(stratum_info$.factor)
        if (!is.finite(total_factor) || total_factor <= 0) {
          abort_samplyr(
            c(
              "The {.val neyman} allocation requires a finite positive sum of {.code N_h * sqrt(variance)}.",
              "i" = "At least one stratum must have a positive {.arg variance}."
            ),
            class = "samplyr_error_alloc_target_non_finite"
          )
        }
        finalize_allocation(
          stratum_info$.factor,
          n_total,
          stratum_info$.N_h,
          alloc
        )
      },
      optimal = {
        var_df <- strata_spec[["variance"]]
        cost_df <- strata_spec$cost
        stratum_info <- join_aux_to_strata(
          stratum_info = stratum_info,
          aux_df = var_df,
          key_vars = strata_spec$vars,
          arg_name = "variance",
          value_col = "var"
        )
        stratum_info <- join_aux_to_strata(
          stratum_info = stratum_info,
          aux_df = cost_df,
          key_vars = strata_spec$vars,
          arg_name = "cost",
          value_col = "cost"
        )
        if (any(stratum_info$var < 0)) {
          abort_samplyr(
            "The values of {.arg variance} must be nonnegative.",
            class = "samplyr_error_aux_variance_bounds"
          )
        }
        if (any(stratum_info$cost <= 0)) {
          abort_samplyr(
            "The values of {.arg cost} must be positive.",
            class = "samplyr_error_aux_cost_bounds"
          )
        }

        stratum_info$.factor <- stratum_info$.N_h *
          sqrt(stratum_info$var) /
          sqrt(stratum_info$cost)
        total_factor <- sum(stratum_info$.factor)
        if (!is.finite(total_factor) || total_factor <= 0) {
          abort_samplyr(
            c(
              "The {.val optimal} allocation requires a finite positive sum of {.code N_h * sqrt(variance / cost)}.",
              "i" = "At least one stratum must have a positive {.arg variance}. When the products or their sum exceed the numeric range, rescale {.arg variance} or {.arg cost} by a common factor, which does not change the allocation."
            ),
            class = "samplyr_error_alloc_target_non_finite"
          )
        }
        finalize_allocation(
          stratum_info$.factor,
          n_total,
          stratum_info$.N_h,
          alloc
        )
      }
    )
  }
  # A rounded random-size fraction still supplies a positive probability.
  zero <- stratum_info$.N_h > 0 & stratum_info$.n_h <= 0
  if (is_random_size_method(draw_spec) && !is_null(frac)) {
    zero[] <- FALSE
  }
  if (any(zero)) {
    abort_samplyr(
      c(
        "Every stratum with units must receive at least one unit, so that its units have a positive inclusion probability.",
        "x" = "Strata with no unit allocated: {format_pool_sample(format_key_labels(stratum_info[zero, , drop = FALSE], strata_label_vars(strata_spec)))}.",
        "i" = "Set {.code min_n = 1} in {.fn draw}, with a total sample size of at least {sum(stratum_info$.N_h > 0)}, one unit per stratum with units. To exclude a stratum from the population, remove its units from the frame."
      ),
      class = "samplyr_error_zero_allocation"
    )
  }
  attr(stratum_info, "n_moved") <- n_moved
  attr(stratum_info, "tied") <- tied
  stratum_info
}
