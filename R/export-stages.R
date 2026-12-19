#' Export the first stages of a sample, the last read as drawn with
#' replacement
#'
#' Stages 1 to k - 1 keep their corrections. Stage k is treated as drawn
#' with replacement within its parents, and its variance includes every
#' stage below it, which gives the ultimate-cluster variance when k is 1.
#' Its units selected with probability 1 are read by `stage_export_units()`.
#' @param stages The kept stages, from `check_export_stages()`.
#' @noRd
build_stages_svydesign <- function(
  x,
  df,
  design,
  executed,
  stages,
  dots,
  nest,
  relax_pps_for_bootstrap = FALSE,
  check_lonely = TRUE,
  every_level = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  k <- length(stages)
  last <- stages[[k]]
  units <- stage_export_units(
    df,
    design,
    executed,
    stages,
    notify = check_lonely
  )
  check_stage_export_support(
    design,
    executed,
    stages,
    units,
    relax_pps_for_bootstrap = relax_pps_for_bootstrap
  )
  df <- units$df
  spec <- units$spec
  kept <- units$kept
  census <- units$census

  id_info <- spec_survey_ids(spec, df)
  df <- id_info$df
  strata <- spec_survey_strata(
    spec,
    df,
    id_stage_indices = id_info$stage_indices
  )
  df <- strata$df
  fpc <- survey_fpc_info(df, kept, stages, id_info$stage_indices)
  df <- fpc$df
  # The stage's term is free-named for it, so it can be edited.
  term <- fpc$fpc_vars[match(last, fpc$stage_indices)]
  # Only a census unit has a census correction. A unit moved down a stage or
  # kept as a draw is read with replacement, as the stage itself is.
  df[[term]][!census] <- if (identical(fpc$scale, "count")) Inf else 0
  df[[term]][census] <- 1
  if (check_lonely && !every_level) {
    warn_export_empty_parents(x, kept, id_info$stage_indices)
    warn_certain_empty_units(x, design, executed)
  }
  resolved <- survey_resolve_pps(
    df = df,
    design = kept,
    stages_executed = stages,
    fpc = fpc,
    relax_pps_for_bootstrap = relax_pps_for_bootstrap
  )
  args <- c(
    list(
      ids = survey_ids_formula(id_info$id_vars),
      strata = strata$formula,
      weights = stats::as.formula("~.weight"),
      fpc = resolved$fpc$formula,
      data = resolved$df,
      nest = nest,
      pps = resolved$pps
    ),
    dots[setdiff(names(dots), "pps")]
  )
  # The correction is omitted for one exported stage with no census, which is
  # read as drawn with replacement.
  if (!any(census) && k == 1L) {
    args$fpc <- NULL
  }
  result <- survey_svydesign(args)
  if (check_lonely) {
    # Only census units are exported as a census. A unit moved down a stage
    # or kept as a draw still varies.
    checked <- spec
    checked$stage[[k]]$census_rows <- census
    warn_lonely_strata(
      checked,
      kept,
      id_info$stage_indices,
      unread = survey_unread_stages(result, spec$n_rows)
    )
  }
  result
}

#' Check support for the last kept stage and any stage promoted below certainty
#' @noRd
check_stage_export_support <- function(
  design,
  executed,
  stages,
  units,
  relax_pps_for_bootstrap = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  k <- length(stages)
  last <- stages[[k]]
  checked_stages <- unique(c(stages, units$active_below_stage))
  for (stage_idx in checked_stages) {
    kind <- survey_stage_kind(design$stages[[stage_idx]]$draw_spec)
    if (identical(kind, "rs_poisson")) {
      if (!identical(stage_idx, executed[1])) {
        abort_problem(multistage_poisson_later_problem(
          stage_idx,
          stage_token(design, stage_idx)
        ))
      }
      if (length(executed) > 1L) {
        abort_problem(multistage_poisson_stage1_problem())
      }
      abort_samplyr(
        c(
          "{.code stages = 1} would treat the Poisson stage as drawn with
           replacement and omit the variance of its random sample size.",
          "i" = "Omit {.arg stages} for the exact Poisson variance, computed
                 with {.fn survey::poisson_sampling}."
        ),
        class = "samplyr_error_survey_argument"
      )
    }
  }

  promoted_check <- unique(c(last, units$promoted_stage))
  unsupported_idx <- promoted_check[vapply(
    promoted_check,
    function(i) {
      identical(survey_stage_kind(design$stages[[i]]$draw_spec), "unsupported")
    },
    logical(1)
  )]
  if (length(unsupported_idx) > 0 && !relax_pps_for_bootstrap) {
    abort_variance_method_unsupported(
      design,
      unsupported_idx,
      call = environment()
    )
  }
  invisible(NULL)
}

#' Systematic stages approximated by a stage-truncated export
#' @noRd
stage_export_systematic_stages <- function(
  x,
  design,
  executed,
  stages,
  every_level = FALSE,
  below_certain = FALSE
) {
  df <- export_rows(
    x,
    design,
    executed,
    every_level = every_level,
    below_certain = below_certain,
    unfielded = TRUE,
    notify = FALSE
  )
  out <- systematic_approximated_stages(design, stages, df, sample = x)
  if (length(stages) < length(executed)) {
    units <- stage_export_units(df, design, executed, stages, notify = FALSE)
    if (length(units$promoted_stage) > 0L && any(units$split)) {
      split <- vctrs::vec_slice(units$df, units$split)
      attr(split, "zero_from") <- attr(df, "zero_from")[units$split]
      out <- c(
        out,
        systematic_approximated_stages(
          design,
          units$promoted_stage,
          split,
          sample = x
        )
      )
    }
  }
  out
}

#' Split certainty parent units by the next stage's strata and units
#'
#' Shared by `stage_export_units()` and `svrep_from_first_stage()`. Combines
#' the lower-stage census check across every stage below the parent with the
#' crossing of certainty parents by the next stage's strata.
#' @noRd
certainty_substage_split <- function(
  df,
  parent_label,
  parent_id,
  sure,
  lower_entries,
  default_stratum = "1",
  allow_drawn = FALSE,
  pool_id = NULL
) {
  n <- nrow(df)
  census <- drawn <- split <- single_below <- cell_census <- rep(FALSE, n)
  if (!any(sure)) {
    return(list(
      census = census,
      drawn = drawn,
      split = split,
      apart = census,
      single_below = single_below,
      cell_census = cell_census,
      stratum_label = NULL,
      cell_id = NULL,
      unit_id = NULL
    ))
  }
  if (length(lower_entries) == 0L) {
    census <- sure
    return(list(
      census = census,
      drawn = drawn,
      split = split,
      apart = census,
      single_below = single_below,
      cell_census = cell_census,
      stratum_label = paste("certainty", parent_label, sep = "\r"),
      cell_id = parent_id,
      unit_id = parent_id
    ))
  }

  whole <- rep(TRUE, n)
  for (e in lower_entries) {
    certain <- (e$certainty %||% rep(FALSE, n)) %in% TRUE
    whole <- whole &
      (if (identical(e$kind, "wr")) {
        certain
      } else {
        certain | is_certainty_probability(e$prob %||% rep(0, n))
      })
  }
  all_whole <- sure &
    as.vector(tapply(whole, parent_id, all)[as.character(parent_id)])

  next_entry <- lower_entries[[1]]
  under <- next_entry$unit$id
  n_under <- tapply(under, parent_id, function(u) length(unique(u[!is.na(u)])))
  single_below <- sure &
    !all_whole &
    as.vector(n_under[as.character(parent_id)]) < 2L

  if (allow_drawn) {
    drawn <- single_below
    # Census units stay in a pool with a certainty unit that has one draw
    # below, if moving them out would make that unit the only one in the pool.
    if (any(drawn) && !is_null(pool_id)) {
      drawn_pools <- unique(pool_id[drawn])
      keep_rows <- !sure | drawn
      rescued_pools <- Filter(
        function(p) {
          in_p <- pool_id == p
          length(unique(parent_id[in_p & keep_rows])) < 2L &&
            any(in_p & all_whole)
        },
        drawn_pools
      )
      if (length(rescued_pools) > 0L) {
        rescue <- pool_id %in% rescued_pools & all_whole
        all_whole[rescue] <- FALSE
        drawn[rescue] <- TRUE
      }
    }
  }

  next_labels <- spec_strata_labels(next_entry, df) %||%
    rep_len(default_stratum, n)
  stratum2 <- paste(next_labels, parent_label, sep = ".")
  stratum_label <- paste("certainty", parent_label, stratum2, sep = "\r")
  cell_id <- group_ids(
    data.frame(parent = parent_id, stratum = next_labels),
    c("parent", "stratum")
  )
  unit_id <- group_ids(
    data.frame(parent = parent_id, unit = under),
    c("parent", "unit")
  )

  candidate <- sure & !all_whole & !drawn
  cell_whole <- rep(FALSE, n)
  if (any(candidate)) {
    by_cell <- tapply(whole[candidate], cell_id[candidate], all)
    cell_whole[candidate] <- as.vector(by_cell[as.character(cell_id[
      candidate
    ])])
  }
  cell_census <- candidate & cell_whole
  census <- all_whole | cell_census
  split <- candidate & !cell_whole
  apart <- census | split

  list(
    census = census,
    drawn = drawn,
    split = split,
    apart = apart,
    single_below = single_below,
    cell_census = cell_census,
    stratum_label = stratum_label,
    cell_id = cell_id,
    unit_id = unit_id
  )
}

#' The units of the last kept stage, as read for the stage export
#'
#' A stage-k unit selected with probability 1 is not a random draw of
#' stage k. With no stage below, or when every stage below selected all of
#' its units, it is a separate census stratum (`census`). When two units or
#' more were selected inside it at the next stage, it is crossed with the
#' next stage's strata and its next-stage units are the clusters. When one
#' unit was selected inside it at the next stage, that stratum cannot
#' estimate the variance below it, so the unit remains a draw of its
#' parent's pool (`drawn`). The variation between the units of that pool
#' then approximates the variance below it, and `notify` reports the
#' approximation. Weights and certainty flags are unchanged.
#' @return A list with the data, the spec, the design with stage k read as
#'   drawn with replacement, and the rows of the census units, the drawn
#'   units, and the units made separate strata (`apart`).
#' @noRd
stage_export_units <- function(df, design, executed, stages, notify = TRUE) {
  k <- length(stages)
  last <- stages[[k]]
  kept <- with_replacement_stage(design, last)
  spec <- export_stage_spec(df, kept, stages)
  entry <- spec$stage[[k]]
  n <- nrow(df)
  sure <- export_stage_sure(entry, design$stages[[last]]$draw_spec, n)
  below <- k < length(executed)
  # Without clusters, an element stage above another has no unit to read.
  if (below && identical(entry$unit$kind, "element")) {
    abort_survey_midstage_element(last)
  }
  if (!any(sure)) {
    return(list(
      df = df,
      spec = spec,
      kept = kept,
      census = rep(FALSE, n),
      drawn = rep(FALSE, n),
      split = rep(FALSE, n),
      apart = rep(FALSE, n),
      active_below_stage = integer(0),
      promoted_stage = integer(0)
    ))
  }
  unit <- stage_path_ids(spec)
  pool_id <- stage_pool_ids(spec)
  lower_stages <- if (below) executed[-seq_len(k)] else integer(0)
  lower_entries <- if (below) {
    export_stage_spec(df, design, lower_stages)$stage
  } else {
    list()
  }
  sub <- certainty_substage_split(
    df = df,
    parent_label = as.character(unit),
    parent_id = unit,
    sure = sure,
    lower_entries = lower_entries,
    allow_drawn = TRUE,
    pool_id = pool_id
  )
  census <- sub$census
  drawn <- sub$drawn
  split <- sub$split
  apart <- sub$apart

  if (any(split)) {
    entry$unit$id[split] <- max(entry$unit$id) + sub$unit_id[split]
    entry$unit$kind <- "cluster"
  }
  if (any(sub$cell_census)) {
    cc <- sub$cell_census
    entry$unit$id[cc] <- max(entry$unit$id) +
      match(sub$cell_id[cc], unique(sub$cell_id[cc]))
    entry$unit$kind <- "cluster"
  }
  if (any(apart)) {
    stratum_col <- free_name(names(df), ".certainty_stratum")
    apart_key <- character(n)
    whole_unit <- census & !sub$cell_census
    apart_key[whole_unit] <- paste0("c:", unit[whole_unit])
    apart_key[sub$cell_census] <- paste0("cc:", sub$cell_id[sub$cell_census])
    apart_key[split] <- paste0("s:", sub$cell_id[split])
    apart_id <- integer(n)
    apart_id[apart] <- match(apart_key[apart], unique(apart_key[apart]))
    df[[stratum_col]] <- apart_id
    user <- c(entry$strata$user, stratum_col)
    entry$strata <- list(
      user = user,
      certainty = NULL,
      id = group_ids(df, user)
    )
  }
  spec$stage[[k]] <- entry
  if (notify && any(sub$single_below)) {
    inform_stage_certainty_drawn(
      spec$stage[[k]]$name,
      length(unique(unit[sub$single_below]))
    )
  }
  next_stage <- if (below) executed[[k + 1L]] else integer(0)
  list(
    df = df,
    spec = spec,
    kept = kept,
    census = census,
    drawn = drawn,
    split = split,
    apart = apart,
    active_below_stage = if (below && any(sure & !census)) {
      next_stage
    } else {
      integer(0)
    },
    promoted_stage = if (below && any(split)) next_stage else integer(0)
  )
}

#' The stages an export keeps, a prefix of those the sample executed
#' @return `NULL` for the full export, otherwise the stage numbers.
#' @noRd
check_export_stages <- function(stages, x, call = caller_env()) {
  if (is_null(stages)) {
    return(NULL)
  }
  executed <- get_stages_executed(x)
  ok <- is.numeric(stages) &&
    length(stages) > 0L &&
    !anyNA(stages) &&
    is_integerish_numeric(stages) &&
    length(stages) <= length(executed) &&
    identical(
      as.integer(round(stages)),
      as.integer(executed[seq_along(stages)])
    )
  if (!ok) {
    abort_samplyr(
      c(
        "{.arg stages} must be the first stages of the sample, such as {.code
         1} or {.code 1:2}.",
        "i" = "{cli::qty(length(executed))}Stage{?s} executed in this sample:
               {executed}."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  as.integer(round(stages))
}

#' Stop with an error for `stages` beyond 1 where the export is already by
#' ultimate clusters
#' @noRd
check_stages_ultimate_only <- function(stages, what, call = caller_env()) {
  if (
    is_null(stages) ||
      (is.numeric(stages) && length(stages) == 1L && isTRUE(stages == 1))
  ) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg stages} must be {.code 1} for {what}.",
      "i" = "Such a sample is exported by ultimate clusters, with its stage-1
             units treated as drawn with replacement, which is the export of
             {.code stages = 1}."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}

#' Stop with an error for `stages` on an export that has no such form
#' @noRd
check_no_export_stages <- function(stages, what, call = caller_env()) {
  if (is_null(stages)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg stages} cannot be used for {what}.",
      "i" = "{.arg stages} keeps the first stages of a single-phase design, and
             such a sample is not exported in that form."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}

#' Stop with an error for `empty_units = "all"` on an export without that form
#' @noRd
check_no_empty_units <- function(empty_units, what, call = caller_env()) {
  if (!identical(empty_units, "all")) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      paste0("{.code empty_units = \"all\"} cannot be used for ", what, "."),
      "i" = "Such a sample is exported with zero rows for its empty primary
             units only, which is {.code empty_units = \"primary\"}."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}
