#' Export the first stages of a sample, the last read as drawn with
#' replacement
#'
#' Stages 1 to k - 1 keep their corrections. Stage k is drawn with
#' replacement within its parents and carries every stage below it, the
#' ultimate-cluster variance when k is 1. Its units taken with probability 1
#' are read by `stage_export_units()`.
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
  # Only a census unit is taken whole: a unit moved down a stage or kept as
  # a draw is read with replacement, as the stage itself is.
  df[[term]][!census] <- if (identical(fpc$scale, "count")) Inf else 0
  df[[term]][census] <- 1
  if (check_lonely) {
    warn_export_empty_parents(x, kept, id_info$stage_indices)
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
  # A design read as drawn with replacement needs no correction term.
  if (!any(census) && k == 1L) {
    args$fpc <- NULL
  }
  result <- survey_svydesign(args)
  if (check_lonely) {
    # Only census units are taken whole in the export. A unit moved down a
    # stage or kept as a draw still varies.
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
          "{.code stages = 1} reads the stage as drawn with replacement, which drops Poisson sample-size variance.",
          "i" = "Omit {.arg stages} to export {.fn survey::poisson_sampling} variance."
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
stage_export_systematic_stages <- function(x, design, executed, stages) {
  df <- export_rows(x, design, executed, notify = FALSE)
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
    # When a pool holds a certainty unit with one draw below and moving its
    # census neighbors apart would leave that unit alone, keep them in the pool.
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

#' The units of the last kept stage, as the stage export reads them
#'
#' A stage-k unit taken with probability 1 is no draw of stage k. With no
#' stage below, or when every stage below took all of its units, it is a
#' census stratum of its own (`census`). When the next stage drew two units
#' or more inside it, it is crossed with the next stage's strata and its
#' next-stage units are the clusters. When the next stage drew one unit
#' inside it, that stratum could not estimate the variance left below it, so
#' the unit stays a draw of its parent's pool (`drawn`). The spread between
#' the units of that pool then stands in for the variance below it, an
#' approximation `notify` reports. Weights and certainty flags are left as
#' recorded.
#' @return A list with the data, the spec, the design with stage k read as
#'   drawn with replacement, and the rows of the census units, the drawn
#'   units, and the units made strata of their own (`apart`).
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
    stratum_col <- free_name(names(df), ".taken_whole")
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
        "{.arg stages} must name the first stages of the sample, such as
         {.code 1} or {.code 1:2}.",
        "i" = "This sample executed {cli::qty(length(executed))}stage{?s}
               {executed}."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  as.integer(round(stages))
}

#' Refuse `stages` beyond 1 where the export is by ultimate clusters already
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
      "{.arg stages} can only be {.code 1} for {what}.",
      "i" = "It is exported by ultimate clusters, its stage-1 units drawn
             with replacement, which is what {.code stages = 1} asks."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}

#' Refuse `stages` on an export that has no such form
#' @noRd
check_no_export_stages <- function(stages, what, call = caller_env()) {
  if (is_null(stages)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg stages} is not available for {what}.",
      "i" = "It truncates the stages of a single-phase design, and this
             export has no such form."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}
