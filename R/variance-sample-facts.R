## What a sample's own draws fix, for variance_estimators() without a frame

#' Pool sizes and takes of each stage, read from what a sample drew
#'
#' The sample's recorded digest has the shape of the ex ante digest the
#' frame route builds, so the same builder reads it. A later stage keeps
#' only the pools of the parents the sample selected, each stage only the
#' units it selected, and certainty counts
#' come from the sample's rows, since a summary digest bins an element
#' stage's chances. The sample's rows stand for the frame where declared
#' variance strata are read, each pool found by its parent's key in the
#' previous stage's record. A stage whose certainty counts or variance
#' strata the record does not give has no fact and stays a risk. `NULL`
#' without a complete digest.
#' @noRd
sample_variance_facts <- function(sample, design, traits, call = caller_env()) {
  digest <- get_frame_digest(sample)
  if (
    is_null(digest) ||
      !identical(digest$status, "complete") ||
      length(digest$stages) != length(traits)
  ) {
    return(NULL)
  }
  certain <- list()
  keys <- list()
  unknown <- logical(length(traits))
  for (pos in seq_along(digest$stages)) {
    record <- digest$stages[[pos]]
    if (pos > 1L) {
      # As the digest's summary reads it, a pool under a parent the sample
      # did not select is resolved from the design alone.
      drawn <- record$pools$chance_status != "design_resolved"
      record$pools <- record$pools[drawn, , drop = FALSE]
    }
    units <- record$units
    if (!is_null(units) && !is_null(record$selected)) {
      picked <- paste(units$pool_id, units$unit_id) %in%
        paste(record$selected$pool_id, record$selected$unit_id)
      record$units <- units[picked, , drop = FALSE]
    }
    keys[[record$stage_id]] <- if (pos == 1L) {
      rep("", nrow(record$pools))
    } else {
      above <- digest$stages[[pos - 1L]]$selected
      as.character(above$key[match(record$pools$parent_unit, above$unit_id)])
    }
    counts <- pool_certainty_counts(record, sample = sample)
    # Without a rule, a stage drawn with replacement takes no unit for sure,
    # as the export reads `.certainty_k`.
    flag <- sample[[stage_column("certainty", traits[[pos]]$stage)]]
    if (
      anyNA(counts) &&
        identical(traits[[pos]]$kind, "wr") &&
        !stage_declares_certainty(sample, traits[[pos]]$stage) &&
        !any(flag %in% TRUE)
    ) {
      counts <- rep(0L, length(counts))
    }
    unknown[pos] <- anyNA(counts) &&
      traits[[pos]]$kind %in% c("pps_wor", "wr")
    certain[[record$stage_id]] <- counts
    digest$stages[[pos]] <- record
  }
  attr(digest, "exante_pool_certain") <- certain
  attr(digest, "exante_pool_keys") <- keys
  rows <- as.data.frame(sample)
  facts <- variance_facts_from_digest(
    digest,
    design,
    traits,
    frame = rows,
    realized = TRUE,
    call = call
  )
  unread <- vapply(
    seq_along(traits),
    function(pos) {
      k <- traits[[pos]]$stage
      !is_null(design$stages[[k]]$strata$variance_strata) &&
        is_null(declared_digest_pool_groups(design, k, rows, digest, pos))
    },
    logical(1)
  )
  facts[!unknown & !unread]
}

#' The design-level variance description of each stage
#'
#' The same kind and unequal-probability rule the export reads through
#' `export_stage_spec()`, without the rows.
#' @noRd
stage_variance_traits <- function(design, stages) {
  n <- length(stages)
  lapply(seq_len(n), function(pos) {
    idx <- stages[pos]
    stage <- design$stages[[idx]]
    draw <- stage$draw_spec
    kind <- survey_stage_kind(draw)
    list(
      stage = idx,
      name = stage_token(design, idx),
      method = draw$method,
      kind = kind,
      unequal = stage_is_unequal(draw, kind),
      # A systematic draw of one PSU per zone is a draw proportional to size.
      systematic = is_systematic_draw(draw) &&
        !draws_one_per_zone(draw),
      clustered = !is_null(stage$clusters),
      stratified = !is_null(stage$strata),
      midstage_element = is_null(stage$clusters) &&
        !is_multi_hit_method(draw) &&
        pos < n,
      random_size = is_random_size_method(draw),
      census = design_takes_every_unit(draw),
      draw = draw
    )
  })
}

#' Pool sizes and takes of each stage, read from a digest
#'
#' The facts the preflight's findings read, built from an ex ante digest.
#' `frame` gives the declared variance strata of each pool and the pools
#' under certainty units drawn with replacement.
#' @noRd
variance_facts_from_digest <- function(
  digest,
  design,
  traits,
  frame,
  realized = FALSE,
  call = caller_env()
) {
  facts <- lapply(seq_along(digest$stages), function(pos) {
    record <- digest$stages[[pos]]
    trait <- traits[[pos]]
    pools <- record$pools
    units <- record$units
    # Count units of chance one before the digest bins an element stage's
    # chances, since a bin can average them away.
    n_cert <- rep(0, nrow(pools))
    if (trait$kind %in% c("pps_wor", "wr")) {
      n_cert <- as.numeric(pool_certainty_counts(
        record,
        attr(digest, "exante_pool_certain")
      ))
      n_cert[is.na(n_cert)] <- 0
    }
    fixed <- !trait$random_size
    if (draws_one_per_zone(trait$draw)) {
      # Exports collapse one-per-zone draws into the plan's variance groups.
      reg <- trait$draw$certainty_plan$register
      zoned <- !is.na(reg$variance_group)
      cells <- unique(
        data.frame(
          zone = paste(reg$stratum, reg$zone),
          variance_group = reg$variance_group
        )[zoned, ]
      )
      take <- as.numeric(tabulate(cells$variance_group))
      whole_certain <- rep(FALSE, length(take))
      whole_pools <- integer(0)
      n_pools <- length(take)
    } else {
      take <- pools$n_target - n_cert
      # As in as_svrepdesign(), a stage-1 pool taken whole above a later stage
      # is a set of certainty units.
      whole_certain <- pos == 1L &&
        length(traits) > 1L &&
        fixed &&
        !identical(trait$kind, "wr") &
        pools$n_target >= pools$N
      whole_pools <- pools$pool_id[whole_certain]
      n_pools <- nrow(pools)
    }
    # Pools taken whole, which an export reads as a take-all stratum.
    pool_census <- if (identical(trait$kind, "wr") || !fixed) {
      rep(FALSE, n_pools)
    } else if (draws_one_per_zone(trait$draw)) {
      whole_certain
    } else {
      pools$n_target >= pools$N
    }
    list(
      stage = trait$stage,
      n_pools = n_pools,
      # A realized digest counts the units the sample selected.
      n_units = if (realized && !is_null(record$selected)) {
        nrow(unique(record$selected[c("pool_id", "unit_id")]))
      } else {
        sum(pools$N)
      },
      n_certainty = sum(n_cert),
      # Any unit of chance one, whatever the method, Poisson included.
      any_certain = sum(
        pool_certainty_counts(record, attr(digest, "exante_pool_certain")),
        na.rm = TRUE
      ) >
        0,
      whole_certain = whole_certain,
      whole_pools = whole_pools,
      fixed = fixed,
      # A pool of one unit taken whole is a census, as the exports read it.
      singleton = if (fixed) take == 1 & !pool_census else rep(FALSE, n_pools),
      takes = take,
      pool_census = pool_census,
      pool_sizes = if (draws_one_per_zone(trait$draw)) take else pools$N,
      pool_certain = if (draws_one_per_zone(trait$draw)) {
        rep(0, n_pools)
      } else {
        n_cert
      },
      # A take of N or more is a census only without replacement. With
      # replacement it counts draws, and the stage still adds variance.
      census = !identical(trait$kind, "wr") &&
        fixed &&
        nrow(pools) > 0 &&
        all(pools$n_target >= pools$N),
      # A with-replacement stage that took every unit with certainty. Forced
      # certainties can exceed the take, which leaves a negative quota.
      all_certain = identical(trait$kind, "wr") &&
        !draws_one_per_zone(trait$draw) &&
        nrow(pools) > 0 &&
        sum(n_cert) > 0 &&
        all(take <= 0),
      parents = unique(pools$parent_unit),
      rows_per_unit = units$n_descendants,
      record = record,
      realized = realized
    )
  })
  for (pos in seq_along(facts)[-1]) {
    facts[[pos]]$empty_parents <- facts[[pos - 1L]]$n_units -
      length(facts[[pos]]$parents)
    parents <- digest$stages[[pos - 1L]]$units
    certain <- if (!is_null(parents) && "is_certainty" %in% names(parents)) {
      parents$unit_id[parents$is_certainty]
    }
    if (!is_null(parents) && length(facts[[pos - 1L]]$whole_pools) > 0L) {
      certain <- union(
        certain,
        parents$unit_id[
          parents$pool_id %in% facts[[pos - 1L]]$whole_pools
        ]
      )
    }
    pools <- digest$stages[[pos]]$pools
    under <- pools$parent_unit %in% certain
    facts[[pos]]$certain_parent_pool <- which(under)
    facts[[pos]]$certain_parent_takes <- facts[[pos]]$takes[under]
    facts[[pos]]$certain_parent_census <- facts[[pos]]$pool_census[under]
    facts[[pos]]$certain_parent_certain <- facts[[pos]]$pool_certain[under]
    # Whether a later stage samples inside the selected units of each of
    # those pools, NA when the frame or the sample decides it.
    facts[[pos]]$certain_parent_below <- pool_samples_below(
      digest,
      traits,
      from = pos,
      pool_ids = pools$pool_id[under],
      census = facts[[pos]]$pool_census[under]
    )
    # One non-certain unit from a larger pool is a singleton. One unit taken
    # whole or with certainty is harmless only when nothing is drawn inside it.
    genuine <- (facts[[pos]]$takes == 1 & !facts[[pos]]$pool_census)[under]
    one <- (pools$n_expected == 1)[under] & !genuine
    below <- if (facts[[pos]]$fixed && any(one)) {
      draws_below_pools(digest, pools$pool_id[under][one], traits, from = pos)
    } else {
      FALSE
    }
    facts[[pos]]$certain_parent_one <- one
    facts[[pos]]$certain_parent_single <- genuine | (one & isTRUE(below))
    facts[[pos]]$certain_parent_unknown <- one & is.na(below)
  }
  if (
    length(facts) == 1L &&
      wr_certain_single_shape(traits) &&
      facts[[1]]$n_certainty > 0
  ) {
    facts[[1]]$certain_child_pools <- wr_certain_child_pools(
      design,
      frame,
      digest,
      traits,
      call = call
    )
  }
  declared_singleton_facts(facts, design, frame, digest)
}

#' The declared variance stratum of each pool of an ex ante digest stage
#'
#' A pool is matched to the frame by its parent's key and its strata, and a
#' label names a group within its parent. `NULL` when the frame does not
#' give every pool's group.
#' @noRd
declared_digest_pool_groups <- function(design, k, frame, digest, pos) {
  cols <- design$stages[[k]]$strata$variance_strata
  frame <- variance_strata_stage_frame(frame, k)
  pools <- digest$stages[[pos]]$pools
  if (!is.data.frame(frame) || !all(cols %in% names(frame)) || !nrow(pools)) {
    return(NULL)
  }
  vars <- design$stages[[k]]$strata$vars
  ancestors <- collect_ancestor_cluster_vars(design, k)
  parent_key <- rep_len(
    attr(digest, "exante_pool_keys")[[pos]] %||% "",
    nrow(pools)
  )
  frame_key <- if (length(ancestors)) {
    digest_path_keys(frame, seq_len(nrow(frame)), ancestors)
  } else {
    rep("", nrow(frame))
  }
  rows <- vctrs::vec_match(
    vctrs::vec_cbind(
      vctrs::new_data_frame(list(.key = parent_key)),
      pools[vars]
    ),
    vctrs::vec_cbind(
      vctrs::new_data_frame(list(.key = frame_key)),
      frame[vars]
    )
  )
  if (anyNA(rows)) {
    return(NULL)
  }
  as.integer(vctrs::vec_group_id(vctrs::vec_cbind(
    vctrs::new_data_frame(list(.key = parent_key)),
    frame[rows, cols, drop = FALSE]
  )))
}

#' Count the singletons of each stage by its declared variance strata
#'
#' survey reads a variance stratum as one stratum, so a design stratum that
#' draws one unit is alone only when its whole variance stratum is. Under a
#' PSU taken with certainty, the replicate strata of its next-stage units are
#' those variance strata too.
#' @noRd
declared_singleton_facts <- function(facts, design, frame, digest) {
  for (pos in seq_along(facts)) {
    fact <- facts[[pos]]
    k <- fact$stage
    if (is_null(k) || is_null(design$stages[[k]]$strata$variance_strata)) {
      next
    }
    group <- declared_digest_pool_groups(design, k, frame, digest, pos)
    if (is_null(group)) {
      next
    }
    drawn <- ifelse(fact$pool_census, 0, fact$takes)
    by_group <- tapply(drawn, group, sum)
    facts[[pos]]$singleton <- drawn > 0 &
      by_group[as.character(group)] == 1
    if (pos == 1L) {
      # The takes of the variance strata, which half-samples split. A stratum
      # taken whole is a stratum of its own within its variance stratum.
      whole <- tapply(ifelse(fact$pool_census, fact$takes, 0), group, sum)
      facts[[pos]]$variance_takes <- c(as.numeric(by_group), whole[whole > 0])
    }
    if (length(fact$certain_parent_pool) > 0L) {
      facts[[pos]] <- declared_certain_parent_facts(
        facts[[pos]],
        group[fact$certain_parent_pool]
      )
    }
  }
  facts
}

#' @noRd
draws_below_pools <- function(view, pool_ids, traits, from = 2L) {
  last <- length(traits)
  if (last == from) {
    return(FALSE)
  }
  if (length(view$stages) < last) {
    return(NA)
  }
  for (k in (from + 1L):last) {
    parents <- view$stages[[k - 1L]]$units
    if (is_null(parents)) {
      return(NA)
    }
    ids <- parents$unit_id[parents$pool_id %in% pool_ids]
    pools <- view$stages[[k]]$pools
    sel <- pools$parent_unit %in% ids
    if (any(sel)) {
      if (identical(traits[[k]]$kind, "wr") || traits[[k]]$random_size) {
        return(NA)
      }
      if (any(pools$n_target[sel] < pools$N[sel])) {
        return(TRUE)
      }
    }
    pool_ids <- pools$pool_id[sel]
  }
  FALSE
}

#' Does a later stage sample inside the units a pool selects?
#'
#' Read bottom up: a stage-k pool samples when its take is below its size,
#' and a pool taken whole samples when one of its units does. A unit samples
#' below when one of its child pools does. A pool of stage `from` is then
#' `FALSE` when none of its units samples below, `TRUE` when every unit
#' does or when it is taken whole and one does, and `NA` when the sample
#' decides it, or the frame does not reach the last stage, or a stage below
#' is drawn with replacement or at random size.
#' @return A logical vector along `pool_ids`.
#' @noRd
pool_samples_below <- function(view, traits, from, pool_ids, census) {
  if (length(pool_ids) == 0L) {
    return(logical(0))
  }
  last <- length(traits)
  if (last == from) {
    return(rep(FALSE, length(pool_ids)))
  }
  units <- view$stages[[from]]$units
  if (length(view$stages) < last || is_null(units)) {
    return(rep(NA, length(pool_ids)))
  }
  any3 <- function(v) {
    if (any(v %in% TRUE)) {
      TRUE
    } else if (anyNA(v)) {
      NA
    } else {
      FALSE
    }
  }
  below <- NULL
  for (k in last:(from + 1L)) {
    pools <- view$stages[[k]]$pools
    flag <- if (identical(traits[[k]]$kind, "wr") || traits[[k]]$random_size) {
      rep(NA, nrow(pools))
    } else {
      pools$n_target < pools$N
    }
    if (!is_null(below)) {
      kunits <- view$stages[[k]]$units
      inner <- if (is_null(kunits)) {
        rep(NA, nrow(pools))
      } else {
        by_pool <- tapply(
          lookup_below(below, kunits$unit_id),
          kunits$pool_id,
          any3
        )
        out <- unname(by_pool[as.character(pools$pool_id)])
        # A pool with no unit listed holds nothing below.
        out[is.na(match(pools$pool_id, kunits$pool_id))] <- FALSE
        out
      }
      flag <- ifelse(
        flag %in% TRUE | inner %in% TRUE,
        TRUE,
        ifelse(is.na(flag) | is.na(inner), NA, FALSE)
      )
    }
    below <- tapply(flag, pools$parent_unit, any3)
  }
  unit_below <- lookup_below(below, units$unit_id)
  vapply(
    seq_along(pool_ids),
    function(i) {
      v <- unit_below[units$pool_id == pool_ids[[i]]]
      if (length(v) == 0L || all(v %in% FALSE)) {
        FALSE
      } else if (
        all(v %in% TRUE) || (isTRUE(census[[i]]) && any(v %in% TRUE))
      ) {
        TRUE
      } else {
        NA
      }
    },
    NA
  )
}

#' The stage-2 pools under the PSUs a stage-1 draw with replacement takes
#' for sure
#'
#' A PSU taken with certainty is taken once, so its stage-2 pools are fixed,
#' although the resolution stops below a draw with replacement because the
#' other PSUs' hits are random. They are resolved with stage 1 read as a
#' census, which builds the same units, and kept for the certain PSUs. The
#' stages below are resolved the same way when the frame reaches them.
#' @return `NULL` when the frame does not resolve those pools. Otherwise a
#'   list of `pools`, a data frame with the population `N`, target
#'   `n_target`, take outside certainty `take` and `census` (taken whole
#'   without replacement) of each pool, and
#'   `samples_below`, whether a later stage draws inside a pool of one
#'   selected unit there (`NA` when the frame does not settle it).
#' @noRd
wr_certain_child_pools <- function(
  design,
  frame,
  digest,
  traits,
  call = caller_env()
) {
  units <- digest$stages[[1]]$units
  if (is_null(units) || !"is_certainty" %in% names(units)) {
    return(NULL)
  }
  certain <- units$unit_id[units$is_certainty %in% TRUE]
  # A stage-1 census keeps its strata and empty-pool policy. Its allocation
  # is dropped with its inputs, since it cannot pair with a fraction.
  census <- design
  census$stages[[1]]$draw_spec <-
    (sampling_design() |> draw(frac = 1))$stages[[1]]$draw_spec
  census$stages[[1]]$draw_spec$on_empty <- design$stages[[1]]$draw_spec$on_empty
  if (!is_null(census$stages[[1]]$strata)) {
    allocation <- c("alloc", "variance", "cost", "cv", "importance", "power")
    census$stages[[1]]$strata[allocation] <- list(NULL)
  }
  several <- !is.data.frame(frame) && length(frame) > 1L
  view_at <- function(depth) {
    tryCatch(
      resolve_exante_digest(
        census,
        if (several && identical(depth, 2L)) frame[1:2] else frame,
        depth = depth,
        call = call
      ),
      samplyr_error = null_unless_internal,
      samplyr_exante_unresolvable = function(e) NULL
    )
  }
  view <- if (length(traits) > 2L) view_at(NULL)
  if (is_null(view)) {
    view <- view_at(2L)
  }
  if (is_null(view) || length(view$stages) < 2L) {
    return(NULL)
  }
  same <- c("unit_id", "pool_id", "n_descendants")
  if (
    !all(same %in% names(view$stages[[1]]$units)) ||
      !identical(view$stages[[1]]$units[same], units[same])
  ) {
    return(NULL)
  }
  record <- view$stages[[2]]
  pools <- record$pools
  n_cert <- rep(0, nrow(pools))
  if (traits[[2]]$kind %in% c("pps_wor", "wr")) {
    n_cert <- as.numeric(pool_certainty_counts(
      record,
      attr(view, "exante_pool_certain")
    ))
    n_cert[is.na(n_cert)] <- 0
  }
  under <- pools$parent_unit %in% certain
  take <- pools$n_target - n_cert
  # Only a pool of one selected unit makes its PSU a one-unit stratum, so
  # only its descendants are read.
  one <- under & pools$n_expected == 1
  below <- if (any(under & take == 0 & pools$N > 1)) {
    # A stage-2 unit taken with certainty is not read here.
    NA
  } else if (any(one)) {
    draws_below_pools(view, pools$pool_id[one], traits)
  } else {
    FALSE
  }
  # A take of N with replacement counts draws, as the exports read it.
  census <- !identical(traits[[2]]$kind, "wr") & pools$n_target >= pools$N
  list(
    pools = data.frame(
      N = pools$N[under],
      n_target = pools$n_target[under],
      take = take[under],
      certain = n_cert[under],
      census = census[under],
      below = pool_samples_below(
        view,
        traits,
        from = 2L,
        pool_ids = pools$pool_id[under],
        census = census[under]
      )
    ),
    samples_below = below
  )
}

#' A stage-1 draw with replacement above a stage of fixed size
#'
#' The design shape `wr_certain_parent_single()` reads: stage 1 drawn with
#' replacement and a fixed take at stage 2, whatever its form, a number, a
#' vector or a table by stratum.
#' @noRd
wr_certain_single_shape <- function(traits) {
  if (length(traits) < 2L || !identical(traits[[1]]$kind, "wr")) {
    return(FALSE)
  }
  !traits[[2]]$random_size
}

#' The pools under a certain parent, merged into their variance strata
#'
#' A pool taken whole stays a stratum of its own. A group of several pools
#' is one replicate stratum, a singleton when it draws one unit.
#' @noRd
declared_certain_parent_facts <- function(fact, group) {
  census <- fact$certain_parent_census
  key <- ifelse(
    census,
    paste0("c", seq_along(group)),
    paste0("g", group)
  )
  f <- factor(key, levels = unique(key))
  sizes <- tabulate(f)
  merged <- sizes > 1L
  pick <- function(v) v[!duplicated(f)]
  takes <- as.numeric(tapply(fact$certain_parent_takes, f, sum))
  below <- as.vector(tapply(fact$certain_parent_below, f, function(b) {
    if (any(b %in% TRUE)) {
      TRUE
    } else if (anyNA(b)) {
      NA
    } else {
      FALSE
    }
  }))
  fact$certain_parent_takes <- takes
  fact$certain_parent_census <- pick(census)
  fact$certain_parent_certain <- as.numeric(tapply(
    fact$certain_parent_certain,
    f,
    sum
  ))
  fact$certain_parent_below <- below
  fact$certain_parent_one <- ifelse(
    merged,
    FALSE,
    pick(fact$certain_parent_one)
  )
  fact$certain_parent_single <- ifelse(
    merged,
    takes == 1,
    pick(fact$certain_parent_single)
  )
  fact$certain_parent_unknown <- ifelse(
    merged,
    FALSE,
    pick(fact$certain_parent_unknown)
  )
  fact
}

#' Does a later stage draw inside the units of some pools of stage `from`?
#'
#' `FALSE` when every pool below them is taken whole, `TRUE` when one of
#' fixed size without replacement is not, and `NA` when the resolution does
#' not reach those stages or one of them is drawn with replacement or at a
#' random size.
#' The below-state of units, FALSE for a unit with no child pool
#' @noRd
lookup_below <- function(below, unit_ids) {
  out <- unname(below[as.character(unit_ids)])
  out[is.na(match(as.character(unit_ids), names(below)))] <- FALSE
  out
}
