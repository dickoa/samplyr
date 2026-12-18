#' Phase 1's design as read for the composed export
#'
#' A systematic phase 2 makes the composed final selection systematic. The
#' final stage has that method, so every export and `variance_estimators()`
#' treat its variance as an approximation. A phase 2 that selected every unit
#' of every pool (`census`) is not a random selection, and phase 1's method is
#' kept. A phase-1 final stage that selected every unit (`census1`) is not a
#' random selection either, so the composed final selection is phase 2's
#' draw, with its method.
#' @noRd
composed_design <- function(design1, design2, census, census1 = FALSE) {
  last <- length(design1$stages)
  draw2 <- design2$stages[[1]]$draw_spec
  if (isTRUE(census1) && !isTRUE(census)) {
    design1$stages[[last]]$draw_spec$method <- draw2$method
    design1$stages[[last]]$draw_spec["mos"] <- list(draw2$mos)
  } else if (identical(draw2$method, "systematic") && !isTRUE(census)) {
    design1$stages[[last]]$draw_spec$method <- "systematic"
  }
  design1
}

#' The single-phase sample that a two-phase export represents, if any
#' @noRd
composed_subsample <- function(x) {
  phase_info <- survey_phase_info(x)
  if (!phase_info$is_twophase || survey_is_activation(phase_info)) {
    return(NULL)
  }
  compose_within_pool_subsample(x) %||% fixed_phase1_subsample(x)
}

#' A row for every unit a sample selected, or `NULL` when that is unknown
#'
#' A unit selected at random can lose every row to an empty stage below.
#' Its record keeps it, as a zero row, and a record without a row proves
#' nothing, so it gives `NULL`.
#' @noRd
sample_every_unit_rows <- function(x, design, stages) {
  records <- sample_empty_parents(x)
  if (any(vapply(records, function(r) is_null(r$rows), logical(1)))) {
    return(NULL)
  }
  export_rows(
    x,
    design,
    stages,
    every_level = TRUE,
    unfielded = TRUE,
    notify = FALSE
  )
}

#' What execution recorded about the empty pools of a stage
#'
#' `"none_empty"` when the record contains no pool of the stage,
#' `"some_empty"` when it contains one, and `"unknown"` when the sample has no
#' record, as for a sample built from another, such as an occasion. At a
#' fixed-size stage a unit is selected in every pool, so only a random-size
#' stage's pools can be empty.
#' @noRd
stage_pool_evidence <- function(x, stage) {
  records <- attr(x, "metadata")$empty_pools
  if (is_null(records)) {
    return("unknown")
  }
  stages <- vapply(records, function(r) as.integer(r$stage), integer(1))
  if (any(stages == as.integer(stage))) "some_empty" else "none_empty"
}

#' Is a random-size stage proved to select every unit of every pool?
#'
#' Only a Bernoulli stage can be, and only where the design and the facts always
#' recorded at execution prove it for every pool, the pools without a row
#' included. Each sufficient proof is listed here. A fraction of one gives every
#' unit an inclusion probability of one, as one value or as a table of ones. A
#' size `n` gives the inclusion probability `min(1, n / N)`, so it proves the
#' stage at stage 1 when every pool is known and shows `n >= N`. `execute()`
#' checks that a table of sizes identifies every stratum of the frame and no
#' other, and rejects a zero size, so in a stratum of the table without a row
#' the draw selected no unit. Every stratum of the table must then have rows
#' whose recorded population count `.fpc_k` is not above its size. One size
#' without strata is one pool, which the rows show. A population count is known
#' only for a pool with rows, so it never proves the stage alone, and the frame
#' digest, which is optional, is not used. One size across strata, or allocated
#' between them, and a stage below the first, whose pools lie inside each
#' parent, have pools that no record of the execution enumerates, so the answer
#' is FALSE.
#' @param stage The stage as designed.
#' @param df1 A row for every selected unit of the sample.
#' @noRd
bernoulli_takes_every_unit <- function(stage, df1, pos, k) {
  draw <- stage$draw_spec
  if (!identical(draw$method, "bernoulli")) {
    return(FALSE)
  }
  frac <- draw$frac
  if (!is_null(frac)) {
    if (is.data.frame(frac)) {
      frac <- frac$frac
    }
    return(is.numeric(frac) && length(frac) > 0L && all(frac == 1))
  }
  size <- draw$n
  count <- df1[[stage_column("fpc", k)]]
  strata <- stage$strata$vars %||% character(0)
  if (pos != 1L || is_null(size) || is_null(count) || nrow(df1) == 0L) {
    return(FALSE)
  }
  if (!is.data.frame(size)) {
    return(length(strata) == 0L && length(size) == 1L && all(size >= count))
  }
  if (
    length(strata) == 0L ||
      !all(c(strata, "n") %in% names(size)) ||
      !all(strata %in% names(df1))
  ) {
    return(FALSE)
  }
  keys <- size[strata]
  # Every stratum of the table has rows, and its size is at least its count.
  all(vctrs::vec_in(keys, df1[strata])) &&
    isTRUE(all(size$n[vctrs::vec_match(df1[strata], keys)] >= count))
}

#' Does every pool of a stage contain as many units as its population count?
#'
#' A pool is a stratum of the stage within one unit of the stage above.
#' `.fpc_<k>` records its population count, infinite for a stage drawn with
#' replacement, which then never qualifies.
#' @noRd
stage_takes_every_unit <- function(df1, spec1, pos, k) {
  count <- df1[[stage_column("fpc", k)]]
  if (is_null(count) || !all(is.finite(count))) {
    return(FALSE)
  }
  n <- nrow(df1)
  parent <- if (pos == 1L) {
    rep(1L, n)
  } else {
    stage_path_ids(list(stage = spec1$stage[seq_len(pos - 1L)], n_rows = n))
  }
  entry <- spec1$stage[[pos]]
  pool <- group_ids(
    data.frame(parent = parent, stratum = entry$strata$id %||% rep(1L, n)),
    c("parent", "stratum")
  )
  taken <- tapply(entry$unit$id, pool, function(u) length(unique(u)))
  recorded <- tapply(count, pool, function(v) v[1])
  all(taken == recorded)
}

#' Phase 2 as a one-phase sample, when phase 1 could select nothing else
#'
#' Exact for every phase-2 method, so it is exported with its own design. Any
#' phase 1 that survey can represent is exported in two phases.
#' @noRd
fixed_phase1_subsample <- function(x) {
  if (!phase1_is_fixed_one_unit(get_prev_phase(x)$sample)) {
    return(NULL)
  }
  metadata <- attr(x, "metadata")
  metadata$prev_phase <- NULL
  new_tbl_sample(
    as.data.frame(x),
    get_design(x),
    get_stages_executed(x),
    seed = attr(x, "seed"),
    metadata = metadata
  )
}

#' The with-replacement stages at which a composed sample has only
#' certainty units
#'
#' Phase 1 is intact, so its record shows the stages at which only
#' certainty units were selected. The composed rows do not, since they are a
#' subset. Phase 2 changes only the sample of the final stage, which is drawn
#' on elements without replacement, so the record still applies to every
#' stage it names.
#' @noRd
composed_certain_wr <- function(phase1) {
  phase_wr_stages_certain(
    phase1,
    get_design(phase1),
    get_stages_executed(phase1)
  )
}

#' Give the phase-2 strata terms a value on every phase-1 row.
#'
#' `spec_survey_strata()` builds the phase-2 terms on the phase-2 rows, so
#' after the join the generated ones are NA on phase-1 rows outside phase 2.
#' `survey::twophase()` reads phase-2 strata on every phase-1 row, because it
#' relates each phase-2 stratum to its phase-1 count, and rejects the NA.
#' A placeholder term is constant, and a combined term is rebuilt from its
#' source variables when phase 1 has them, which is the case for the design's
#' stratification variables because the phase-2 frame is the phase-1 sample.
#' A term that refers to a user variable already has phase-1 values.
#' @noRd
complete_phase2_strata <- function(df, strata) {
  for (i in seq_along(strata$vars)) {
    v <- strata$vars[i]
    if (identical(strata$kinds[i], "placeholder")) {
      df[[v]] <- "all"
    } else if (identical(strata$kinds[i], "combined")) {
      src <- strata$sources[[i]]
      if (
        all(src %in% names(df)) &&
          !anyNA(unlist(lapply(src, function(s) df[[s]])))
      ) {
        df[[v]] <- group_ids(df, src)
      }
    }
  }
  df
}

#' The stages drawn with replacement at which a phase selected only
#' certainty units
#'
#' At such a stage each unit was selected once with certainty, so the stage
#' is a census. Only a recorded certainty counts: expected hits of one, a
#' missing flag or a sample size equal to the number of units allow a random
#' draw. The rows alone do not show it, because a unit selected at random can
#' lose every row to an empty stage below. So every unit selected in the
#' phase is read, from its execution record when it has no row, and a record
#' that keeps no row proves nothing. A sample changed after execution proves
#' nothing either, because its rows may not include every unit selected in
#' the phase. The record of every executed stage is read regardless of
#' `stages`, because a unit that lost its rows is known only from the stage
#' below it. A sample composed from a second phase keeps the evidence of its
#' unchanged phase 1.
#' @param x The phase's sample.
#' @param stages The stages to report on.
#' @noRd
phase_wr_stages_certain <- function(x, design, stages) {
  carried <- attr(x, "metadata")$composed_certain_wr
  if (!is_null(carried)) {
    return(as.integer(intersect(carried, stages)))
  }
  if (!sample_realization_status(x)$ok) {
    return(integer(0))
  }
  all_certain <- function(df, k) {
    flag <- df[[stage_column("certainty", k)]]
    nrow(df) > 0L && !is_null(flag) && all(flag %in% TRUE)
  }
  rows <- as.data.frame(x)
  wr <- Filter(
    function(k) {
      identical(survey_stage_kind(design$stages[[k]]$draw_spec), "wr") &&
        all_certain(rows, k)
    },
    stages
  )
  if (length(wr) == 0L) {
    return(integer(0))
  }
  every <- sample_every_unit_rows(x, design, get_stages_executed(x))
  if (is_null(every)) {
    return(integer(0))
  }
  as.integer(Filter(function(k) all_certain(every, k), wr))
}
