## Drawing the later stages one occasion at a time

#' Draw the remaining stages under the units of one occasion
#'
#' `execute(master, listing, period = p, subround = s)` runs an ordinary
#' continuation on a view of the master that contains only the units active at
#' occasion `t`, so every check and message of a continuation applies. The rows
#' drawn are kept with the master, whose own rows do not change. The call that
#' draws the last occasion returns the completed sample.
#' @noRd
draw_occasion <- function(
  master,
  occasion,
  frames,
  stages,
  seed,
  panels,
  panel_stage,
  small_pool,
  reps,
  frame_digest_given = FALSE,
  call = caller_env()
) {
  record <- check_occasion_draw_call(
    master,
    stages = stages,
    panels = panels,
    panel_stage = panel_stage,
    small_pool = small_pool,
    reps = reps,
    frame_digest_given = frame_digest_given,
    call = call
  )
  occasion <- check_occasion_declared(occasion, record$schedule, call = call)
  draws <- occasion_draws(master)
  drawn <- occasion_draws_drawn(draws)
  if (occasion %in% drawn) {
    abort_samplyr(
      c(
        "The later stages of {occasion_phrase(occasion, record$schedule)} are
         already drawn.",
        "i" = "Each occasion is drawn once. Drawn so far:
               {occasion_phrase(drawn, record$schedule)}."
      ),
      class = "samplyr_error_occasion_already_drawn",
      call = call
    )
  }

  opening <- occasion_opening_panels(record, occasion)
  permanent <- panel_permanent_rows(master, record)
  # Permanent units form one cohort, from the first occasion drawn.
  with_permanent <- any(permanent) &&
    !any(vapply(draws, function(d) isTRUE(d$permanent), logical(1)))
  keep <- (master$.panel %in% opening & !permanent) |
    (with_permanent & permanent)
  if (!any(keep)) {
    abort_occasion_opens_nothing(
      master,
      record,
      occasion,
      opening,
      drawn,
      call = call
    )
  }
  view <- occasion_draw_view(master, keep)
  prior <- master_executed_digest(master)
  frames <- occasion_listing_hits(frames, master, view)
  listing <- frames
  exclusion <- cohort_exclusion(
    master,
    record,
    draws,
    frames,
    view,
    call = call
  )
  frames <- exclusion$frames
  # The sample sizes of the draw are set on the entire listing.
  takes <- exclusion$takes
  if (!is_null(takes)) {
    sized <- get_design(view)
    sized$stages[[takes$stage]]$draw_spec$cohort_takes <- takes
    attr(view, "design") <- sized
  }
  # The inner call has the listing as a value, so an error raised there
  # is reported against the call the user wrote.
  piece <- withCallingHandlers(
    rlang::inject(execute(
      view,
      !!!frames,
      stages = stages,
      seed = seed,
      frame_digest = prior$privacy$mode %||% "none"
    )),
    rlang_error = function(cnd) {
      if (is.call(cnd$call) && identical(cnd$call[[1L]], quote(execute))) {
        cnd$call <- rlang::frame_call(call)
        rlang::cnd_signal(cnd)
      }
    },
    # Units of earlier cohorts were left out, so taking the rest is no census.
    samplyr_warning_census = function(cnd) {
      if (!is_null(exclusion$pools)) {
        warn_cohort_census(cnd$stage, cnd$payload, call = call)
        invokeRestart("muffleWarning")
      }
    }
  )

  # The design kept with the draw does not have them.
  if (!is_null(takes)) {
    kept <- get_design(piece)
    kept$stages[[takes$stage]]$draw_spec$cohort_takes <- NULL
    attr(piece, "design") <- kept
  }
  meta <- attr(piece, "metadata")
  master_parents <- attr(master, "metadata")$empty_parents
  # Numbered after the earlier draws, so an occasion or window that reads
  # several cohorts names each unit once.
  rows <- cohort_reweight(as.data.frame(piece), exclusion$pools)
  used <- unlist(lapply(draws, function(d) d$rows$.sample_id))
  rows$.sample_id <- rows$.sample_id + max(c(0L, used))
  draw <- list(
    occasion = occasion,
    active_panels = opening,
    permanent = with_permanent,
    seed = attr(piece, "seed"),
    stages = setdiff(get_stages_executed(piece), get_stages_executed(master)),
    frame_schedule = meta$frame_schedule,
    execution_environment = meta$execution_environment,
    executed_at = meta$executed_at,
    rows = rows,
    empty_parents = utils::tail(
      meta$empty_parents,
      length(meta$empty_parents) - length(master_parents)
    ),
    empty_pools = utils::tail(
      meta$empty_pools,
      length(meta$empty_pools) - length(attr(master, "metadata")$empty_pools)
    ),
    design = get_design(piece),
    frame_digest = occasion_draw_digest_part(prior, read_frame_digest(piece))
  )
  warn_cohort_shortfall(master, record, draws, listing, draw, occasion, call)
  if (schedule_has_cohorts(record$schedule)) {
    draw$frame_digest <- record_cohort_exclusion(
      draw$frame_digest,
      prior,
      view,
      exclusion$pools,
      get_design(piece)
    )
  }
  draws <- c(draws, list(draw))

  # A panel with several cohorts keeps drawing, so its master never closes.
  pending <- setdiff(
    occasion_draws_required(master, record),
    c(drawn, occasion)
  )
  if (length(pending) == 0L && !schedule_has_cohorts(record$schedule)) {
    return(complete_occasion_draws(master, draws))
  }
  meta <- attr(master, "metadata")
  meta$per_occasion_draws <- draws
  # The master's digest then records every cohort drawn so far.
  if (schedule_has_cohorts(record$schedule) && !is_null(prior)) {
    meta$frame_digest <- cohort_master_digest(master, draws) %||% prior
  }
  attr(master, "metadata") <- meta
  master
}

#' Guards for drawing the later stages of one occasion
#'
#' The master must be a single unmodified sample with a periods assignment.
#' `execute()` routes here only with stages left to draw. Inputs fixed at the
#' master draw are rejected by name. `stages` is accepted when it names every
#' remaining stage, which a single listing for several stages requires.
#' @noRd
check_occasion_draw_call <- function(
  master,
  stages,
  panels,
  panel_stage,
  small_pool,
  reps,
  frame_digest_given = FALSE,
  call = caller_env()
) {
  check_single_replicate(master, "execute", call = call)
  check_sample_unmodified(master, "execute", call = call)

  supplied <- c(
    if (!is_null(panels)) "panels",
    if (!is_null(panel_stage)) "panel_stage",
    if (!is_null(small_pool)) "small_pool",
    if (!is_null(reps)) "reps",
    if (isTRUE(frame_digest_given)) "frame_digest"
  )
  if (length(supplied) > 0L) {
    abort_samplyr(
      c(
        "To draw the later stages of an occasion, {.fn execute} accepts a
         listing, {.arg seed} and {.arg stages} only.",
        "x" = "Also given: {supplied}.",
        "i" = "The panel assignment was fixed when the master was drawn.",
        if (isTRUE(frame_digest_given)) {
          c("i" = "The frame digest is extended from the digest of the master.")
        }
      ),
      class = "samplyr_error_occasion_extra_arguments",
      call = call
    )
  }

  design <- get_design(master)
  remaining <- remaining_stages(master)
  if (!is_null(stages)) {
    stages <- normalize_stage_selector(
      stages,
      seq_along(design$stages),
      what = "stages of this design",
      call = call
    )
    if (!setequal(stages, remaining)) {
      abort_samplyr(
        c(
          "The draw of an occasion must cover every remaining stage.",
          "x" = "{.arg stages} names {stages}, and the remaining
                 {cli::qty(length(remaining))}stage{?s} {?is/are}
                 {remaining}.",
          "i" = "Omit {.arg stages}, or give {.code stages = {remaining}}."
        ),
        class = "samplyr_error_occasion_draw_stages",
        call = call
      )
    }
  }

  record <- sample_panel_record(master)
  if (!is_null(record)) {
    record <- prepare_panel_record(record, "An occasion draw", call = call)
  }
  if (is_null(record) || is_null(record$schedule)) {
    abort_samplyr(
      c(
        "Later stages are drawn one occasion at a time only for a master with a
         rotation schedule or {.code panels = subrounds(k)}.",
        "x" = if (is_null(record)) {
          "This sample has no panel assignment."
        } else {
          "The panels of this sample declare no occasion."
        },
        "i" = "Draw the later stages in one call:
               {.code execute(master, listing)}."
      ),
      class = "samplyr_error_occasion_draw_unsupported",
      call = call
    )
  }
  record
}

#' Stop with an error for an occasion that opens no cohort, naming the source
#' of its units
#' @noRd
abort_occasion_opens_nothing <- function(
  master,
  record,
  occasion,
  opening,
  drawn,
  call = caller_env()
) {
  active <- occasion_active_panels(record, occasion)
  present <- intersect(active, unique(master$.panel))
  sources <- sort(unique(cohort_opening(record, present, occasion)))
  done <- intersect(sources, drawn)
  where <- occasion_phrase(occasion, record$schedule)
  abort_samplyr(
    c(
      if (length(opening) == 0L) {
        "No cohort opens at {where}, so no unit is drawn there."
      } else {
        "No unit of the panels opening a cohort at {where} is in the master, so
         no unit is drawn there."
      },
      "i" = if (length(sources) == 0L) {
        "No unit of the master is active at {where}."
      } else if (length(done) == length(sources)) {
        "The units active at {where} were drawn at
         {occasion_phrase(sources, record$schedule)},
         and
         {.code execute(master, {occasion_code(record$schedule, occasion)})}
         returns the occasion."
      } else {
        "The units active at {where} are drawn at
         {occasion_phrase(sources, record$schedule)},
         with
         {.code execute(master, listing, period = p, subround = s)} for each,
         and then {.code execute(master, {occasion_code(record$schedule,
         occasion)})} returns the occasion."
      }
    ),
    class = "samplyr_error_occasion_already_drawn",
    call = call
  )
}

#' The units one cohort's draw selected, with or without rows
#'
#' A unit in which a later stage found or drew nothing has no row. Its draw
#' records it, among the parents without units or the pools without a
#' selection, and it was selected as the others were.
#' @param vars The columns of the units and of their parents.
#' @param stage The first stage of the draw, which selected the units.
#' @return A data frame of `vars`, with one row per row of the draw and of
#'   its records.
#' @noRd
cohort_draw_units <- function(draw, vars, stage) {
  records <- Filter(
    function(r) r$stage > stage && all(vars %in% names(r$rows)),
    c(draw$empty_parents, draw$empty_pools)
  )
  parts <- c(list(draw$rows), lapply(records, `[[`, "rows"))
  dplyr::bind_rows(lapply(parts, function(p) as.data.frame(p)[vars]))
}

#' Leave out of a cohort's listing the units drawn by earlier cohorts
#'
#' Only under a schedule with cohorts, and only in a primary unit drawn
#' before. Each pool's count of units left out is kept, so the draw can be
#' weighted to the entire listing. A primary unit drawn before with none of
#' its earlier units in the listing is rejected, judged on the units with
#' rows: that listing was already cut, and those units could not be counted
#' again. One missing some of them is drawn, and they are read as removed
#' from the population. A warning is given only for the units of a primary
#' unit's latest cohort, so each is reported once.
#' @return The frames to draw from and the pools' counts, or `NULL` counts
#'   when nothing is left out.
#' @noRd
cohort_exclusion <- function(
  master,
  record,
  draws,
  frames,
  view,
  call = caller_env()
) {
  # A replay passes the call's frames as one list.
  if (
    length(frames) == 1L &&
      is.list(frames[[1L]]) &&
      !is.data.frame(frames[[1L]])
  ) {
    frames <- frames[[1L]]
  }
  none <- list(frames = frames, pools = NULL)
  if (
    !schedule_has_cohorts(record$schedule) ||
      length(draws) == 0L ||
      length(frames) == 0L
  ) {
    return(none)
  }
  design <- get_design(master)
  stage <- min(remaining_stages(master))
  spec <- design$stages[[stage]]
  listing <- as.data.frame(frames[[1L]])
  # Each hit of a with-replacement unit is its own pool, so a listing without
  # hit numbers gets one row per hit, and exclusions apply per hit.
  hit_cols <- setdiff(
    intersect(
      stage_columns(record$key_vars, "draw"),
      names(view)
    ),
    names(listing)
  )
  hit_by <- intersect(setdiff(record$key_vars, hit_cols), names(listing))
  if (length(hit_cols) > 0L && length(hit_by) > 0L) {
    # Only the hits of the panels this occasion opens.
    hits <- vctrs::vec_unique(as.data.frame(view)[c(hit_by, hit_cols)])
    listing <- dplyr::left_join(
      listing,
      hits,
      by = hit_by,
      relationship = "many-to-many"
    )
    frames[[1L]] <- listing
  }
  # Key listing rows to master units by the unit variables, as the draw does.
  # Strata may be absent from the listing and come down from the master.
  psu_vars <- intersect(record$key_vars, names(listing))
  strata_vars <- spec$strata$vars %||% character(0)
  listing <- carry_unit_columns(listing, master, psu_vars, strata_vars)
  # Clusters are nested in strata, so the strata name the same units and
  # separate ids numbered within each stratum.
  unit_vars <- unique(c(psu_vars, strata_vars, spec$clusters$vars))
  pool_vars <- unique(c(psu_vars, strata_vars))
  # A listing without them is rejected by the draw itself.
  if (length(psu_vars) == 0L || !all(unit_vars %in% names(listing))) {
    return(none)
  }

  selected <- lapply(draws, cohort_draw_units, vars = unit_vars, stage = stage)
  earlier <- dplyr::bind_rows(selected)
  used <- make_group_key(earlier, unit_vars)
  listed <- make_group_key(listing, unit_vars)
  dropped <- listed %in% used
  psu_listed <- make_group_key(listing, psu_vars)
  psu_used <- make_group_key(earlier, psu_vars)
  psu_now <- make_group_key(as.data.frame(view), psu_vars)
  drawn_now <- intersect(unique(psu_now), unique(psu_used))
  # A listing can lack every vacant unit, so only units with rows count here.
  sampled <- dplyr::bind_rows(lapply(draws, `[[`, "rows"))
  psu_sampled <- make_group_key(sampled, psu_vars)
  kept_psu <- psu_sampled[make_group_key(sampled, unit_vars) %in% listed]
  cut <- setdiff(
    intersect(drawn_now, intersect(psu_listed, psu_sampled)),
    kept_psu
  )
  if (length(cut) > 0L) {
    abort_samplyr(
      c(
        "The listing for this cohort lacks every unit drawn by earlier
         cohorts in {length(cut)} primary unit{?s}.",
        "i" = "Pass the full listing. {.fn execute} excludes the units drawn
               before and computes the weights of the new cohort on the whole
               listing, so that it estimates the whole population."
      ),
      class = "samplyr_error_cohort_listing",
      call = call
    )
  }
  # Warn once of latest-cohort units missing from the listing, reading the
  # cohort from the panels each draw opened, since an empty cohort has no row.
  position <- rep(seq_along(selected), vapply(selected, nrow, integer(1)))
  master_rows <- as.data.frame(master)
  at <- match(psu_used, make_group_key(master_rows, psu_vars))
  panel <- master_rows$.panel[at]
  permanent <- panel_permanent_rows(master, record)[at]
  last_draw <- integer(length(at))
  for (d in seq_along(draws)) {
    took <- (panel %in% draws[[d]]$active_panels & !permanent) |
      (isTRUE(draws[[d]]$permanent) & permanent)
    last_draw[took] <- d
  }
  latest <- position == last_draw
  returning <- latest & psu_used %in% drawn_now & psu_used %in% psu_listed
  missing <- unique(used[returning & !used %in% listed])
  if (length(missing) > 0L) {
    n_psu <- length(unique(psu_used[returning & used %in% missing]))
    warn_samplyr(
      c(
        "The listing for this cohort lacks {length(missing)} unit{?s} drawn
         by earlier cohorts, in {n_psu} primary unit{?s}.",
        "i" = "They are treated as gone from the population, and the weights
               of the new cohort are computed on the listing.",
        "i" = "If they were removed from the listing, pass the full listing."
      ),
      class = "samplyr_warning_cohort_listing",
      call = call
    )
  }
  if (!any(dropped)) {
    return(none)
  }

  # Units, not rows, are counted: a listing may contain several rows per unit.
  units <- !duplicated(listed)
  pool <- make_group_key(listing, pool_vars)
  remaining <- c(tapply(units & !dropped, pool, sum))
  left_out <- c(tapply(units & dropped, pool, sum))
  check_cohort_exhausted(
    listing[pool_vars],
    pool,
    psu_listed %in% drawn_now,
    remaining,
    left_out,
    call = call
  )
  frames[[1L]] <- frames[[1L]][!dropped, , drop = FALSE]
  excluded_key <- cohort_pool_key(psu_listed, listing[strata_vars])
  list(
    frames = frames,
    # Only the primary units drawn in at this occasion are sized.
    takes = cohort_listing_takes(
      listing[units & psu_listed %in% psu_now, , drop = FALSE],
      spec,
      stage,
      psu_vars,
      strata_vars
    ),
    pools = list(
      vars = pool_vars,
      stage = stage,
      factor = (remaining + left_out) / remaining,
      psu_vars = psu_vars,
      strata_vars = strata_vars,
      excluded = c(tapply(units & dropped, excluded_key, sum))
    )
  )
}

#' Warn of pools too small for the cohorts of the schedule
#'
#' After a cohort's draw, a pool is too small when its units not drawn by
#' any cohort are fewer than this cohort's sample size there times the
#' number of cohorts still to open in the panel of its primary unit. A later
#' cohort would then be rejected, so the first draw on the listing reports
#' it.
#' @noRd
warn_cohort_shortfall <- function(
  master,
  record,
  draws,
  frames,
  draw,
  occasion,
  call = caller_env()
) {
  rows <- draw$rows
  if (!schedule_has_cohorts(record$schedule) || nrow(rows) == 0L) {
    return(invisible(NULL))
  }
  if (
    length(frames) == 1L &&
      is.list(frames[[1L]]) &&
      !is.data.frame(frames[[1L]])
  ) {
    frames <- frames[[1L]]
  }
  if (length(frames) == 0L) {
    return(invisible(NULL))
  }
  stage <- min(remaining_stages(master))
  spec <- get_design(master)$stages[[stage]]
  listing <- as.data.frame(frames[[1L]])
  psu_vars <- intersect(record$key_vars, names(listing))
  strata_vars <- spec$strata$vars %||% character(0)
  listing <- carry_unit_columns(listing, master, psu_vars, strata_vars)
  unit_vars <- unique(c(psu_vars, strata_vars, spec$clusters$vars))
  pool_vars <- unique(c(psu_vars, strata_vars))
  if (
    length(psu_vars) == 0L ||
      !all(unit_vars %in% names(listing)) ||
      !all(unit_vars %in% names(rows))
  ) {
    return(invisible(NULL))
  }

  # Each hit of a unit drawn with replacement is a pool of the entire listing.
  hits <- intersect(stage_columns(record$key_vars, "draw"), names(rows))
  units <- vctrs::vec_unique(listing[unit_vars])
  selected <- function(d) cohort_draw_units(d, c(unit_vars, hits), stage)
  drawn <- vctrs::vec_unique(dplyr::bind_rows(
    lapply(c(draws, list(draw)), selected)
  ))
  drawn <- drawn[vctrs::vec_in(drawn[unit_vars], units), , drop = FALSE]
  taken <- vctrs::vec_unique(selected(draw))
  pools <- vctrs::vec_unique(taken[c(pool_vars, hits)])
  pool_key <- make_group_key(pools, c(pool_vars, hits))
  count <- function(x, vars, key) {
    tabulate(match(make_group_key(x, vars), key), length(key))
  }
  take <- count(taken, c(pool_vars, hits), pool_key)
  base <- make_group_key(pools, pool_vars)
  listed <- count(units, pool_vars, unique(base))[match(base, unique(base))]
  n_left <- listed - count(drawn, c(pool_vars, hits), pool_key)

  # Cohorts each panel has not drawn yet; permanent units open none.
  schedule <- record$schedule
  opens <- schedule$active &
    schedule$visit %in% 1L &
    !schedule$occasion %in% c(occasion_draws_drawn(draws), occasion)
  master_rows <- as.data.frame(master)
  # Two hits of one unit can be in different panels.
  at <- match(
    make_group_key(pools, c(psu_vars, hits)),
    make_group_key(master_rows, c(psu_vars, hits))
  )
  panel <- master_rows$.panel[at]
  future <- vapply(
    panel,
    function(p) sum(opens & schedule$panel == p),
    integer(1)
  )
  future[panel_permanent_rows(master, record)[at]] <- 0L

  n_needed <- take * future
  short <- n_left < n_needed
  if (!any(short)) {
    return(invisible(NULL))
  }
  keys <- vctrs::vec_slice(pools[pool_vars], short)
  n <- nrow(keys)
  warn_samplyr(
    c(
      "Stage {stage}: {n} pool{?s} {?has/have} too few units for the
       cohorts of the schedule.",
      "x" = "{cli::qty(n)}Pool{?s}: {format_pool_sample(format_key_preview(keys))}.",
      "i" = "{cli::qty(n)}{?It has/Each has} fewer undrawn units than the
             sample size of this cohort times the cohorts still to open. A
             later cohort then selects fewer units, or stops with an error
             once no unit is left, unless units are added to the listing.",
      "i" = "Select fewer units per cohort, or list new units in
             {cli::qty(n)}{?that pool/those pools} before {?its/their} next
             cohort."
    ),
    class = "samplyr_warning_cohort_shortfall",
    stage = stage,
    operation = "cohort_shortfall",
    payload = list(
      pool_keys = keys,
      n_left = n_left[short],
      n_needed = n_needed[short]
    ),
    call = call
  )
  invisible(NULL)
}

#' Each pool's sample size, set on the entire listing
#'
#' A cohort is drawn from the units left by earlier cohorts, but `frac` and
#' an allocation set its sample size on every unit listed, as `n` is, so each
#' cohort has the same share of the listing. A sample size above the units
#' left selects them all, which the draw reports. `NULL` when the sample size
#' does not depend on the pool's size.
#' @noRd
cohort_listing_takes <- function(units, spec, stage, psu_vars, strata_vars) {
  draw <- spec$draw_spec
  if (is_null(draw$frac) && is_null(spec$strata$alloc)) {
    return(NULL)
  }
  parents <- split_row_indices(units, psu_vars)
  table <- vctrs::vec_rbind(
    !!!lapply(parents$indices, function(rows) {
      pool <- units[rows, , drop = FALSE]
      if (length(strata_vars) == 0L) {
        out <- pool[1L, psu_vars, drop = FALSE]
        out$n <- draw$n %||% frac_pool_size(nrow(pool), draw$frac, draw)
        return(out)
      }
      groups <- split_row_indices(pool, strata_vars)$indices
      info <- calculate_stratum_sizes(
        stratum_info_from_groups(pool, strata_vars, groups),
        spec$strata,
        draw
      )
      out <- pool[
        vapply(groups, `[[`, integer(1), 1L),
        unique(c(psu_vars, strata_vars)),
        drop = FALSE
      ]
      out$n <- info$.n_h
      out
    })
  )
  rownames(table) <- NULL
  list(
    stage = stage,
    psu_vars = psu_vars,
    strata_vars = strata_vars,
    table = table
  )
}

#' Report a cohort stage at which every unit left by earlier cohorts was
#' selected
#'
#' The census warning states that the stage contributes no variance. A cohort is
#' weighted to the entire listing, so where earlier cohorts drew from a pool its
#' units still vary between samples.
#' @noRd
warn_cohort_census <- function(stage, x, call = caller_env()) {
  warn_samplyr(
    c(
      "Stage {stage}: every unit not drawn by earlier cohorts is selected,
       in the pools of this call.",
      "x" = "Requested {x$n_requested}
             {plural_quantity(x$n_requested)}unit{?s}, selected all
             {x$n_actual} available.",
      pool_lines(x, "Exhausted pools"),
      "i" = "Where earlier cohorts drew from a pool, the weights of the new
             cohort are computed on the whole listing, so the stage still has
             sampling variance there."
    ),
    class = "samplyr_warning_census",
    stage = stage,
    operation = "population_cap",
    payload = x,
    call = call
  )
}

#' Stop with an error for a cohort whose pools were selected in full by
#' earlier cohorts
#'
#' With the earlier units left out, such a pool has no row, so the draw would
#' never read it. A stratum would drop out of the totals, and a primary unit
#' would be read as empty although it is not.
#' @noRd
check_cohort_exhausted <- function(
  keys,
  pool,
  now,
  remaining,
  left_out,
  call = caller_env()
) {
  gone <- names(remaining)[remaining == 0L & left_out > 0L]
  at <- now & pool %in% gone
  if (!any(at)) {
    return(invisible(NULL))
  }
  pools <- vctrs::vec_unique(vctrs::vec_slice(keys, at))
  n <- nrow(pools)
  abort_samplyr(
    c(
      "In {n} pool{?s} of this cohort, every unit was drawn by earlier
       cohorts.",
      "x" = "{cli::qty(n)}Pool{?s}: {format_pool_sample(format_key_preview(pools))}.",
      "i" = "A cohort is drawn from the units not drawn by earlier cohorts,
             so the listing requires new units in every pool of the cohort.",
      "i" = "List the units added since, or select fewer units per
             cohort."
    ),
    class = "samplyr_error_cohort_exhausted",
    call = call
  )
}

#' A cohort pool's key from its primary unit's key and its strata
#'
#' Strata are read as text, so a pool of the listing and the same pool of
#' the digest, which stores them as text, get one key.
#' @noRd
cohort_pool_key <- function(psu_key, strata) {
  df <- data.frame(.psu = psu_key, stringsAsFactors = FALSE)
  for (v in names(strata)) {
    df[[v]] <- as.character(strata[[v]])
  }
  make_group_key(df, names(df))
}

#' Record in a cohort's digest the units left out by its exclusion
#'
#' Each pool of the cohort stage has `n_excluded`, the units of its listing
#' drawn by earlier cohorts. The recorded `chance` values stay those of the
#' draw, over the `N` units left, and `chance * N / (N + n_excluded)` is the
#' value used for the weights. No unit is left out for a first cohort or at
#' a stage below the cohort stage.
#' @noRd
record_cohort_exclusion <- function(part, prior, view, pools, design) {
  if (is_null(part)) {
    return(part)
  }
  part$stages <- lapply(part$stages, function(stage) {
    n <- rep(0L, nrow(stage$pools))
    if (!is_null(pools) && identical(stage$stage_id, pools$stage)) {
      n <- cohort_pools_excluded(stage, prior, view, pools, design)
    }
    stage$pools$n_excluded <- n
    stage
  })
  part
}

#' The units left out of each pool of a cohort stage
#'
#' A pool is found by its parent, the master's unit above it, and its
#' strata. `NA` for a pool whose parent the master's digest does not name.
#' @noRd
cohort_pools_excluded <- function(stage, prior, view, pools, design) {
  ids <- vapply(prior$stages, function(s) s$stage_id, integer(1))
  parent <- prior$stages[[match(stage$stage_id - 1L, ids)]]
  view <- as.data.frame(view)
  vars <- collect_ancestor_cluster_vars(design, stage$stage_id)
  view_keys <- digest_path_keys(view, seq_len(nrow(view)), vars)
  sel <- parent$selected
  pool_keys <- sel$key[match(stage$pools$parent_unit, sel$unit_id)]
  # A pool under a unit drawn with replacement is the pool of one hit.
  hits <- stage_columns(names(view), "draw")
  if (length(hits) > 0L && !is_null(stage$pools$parent_occurrence)) {
    hit <- hits[which.max(stage_column_stage(hits, "draw"))]
    view_keys <- make_group_key(
      data.frame(key = view_keys, hit = view[[hit]]),
      c("key", "hit")
    )
    pool_keys <- make_group_key(
      data.frame(key = pool_keys, hit = stage$pools$parent_occurrence),
      c("key", "hit")
    )
  }
  at <- match(pool_keys, view_keys)
  psu_key <- make_group_key(
    view[at, pools$psu_vars, drop = FALSE],
    pools$psu_vars
  )
  key <- cohort_pool_key(psu_key, stage$pools[pools$strata_vars])
  n <- as.integer(unname(pools$excluded[key]))
  n[is.na(at)] <- NA_integer_
  n
}

#' Copy columns of the master's primary units onto a listing
#'
#' Only columns the listing lacks. A listing row under no unit of the
#' master gets `NA`, and no draw reaches it.
#' @noRd
carry_unit_columns <- function(listing, master, by, vars) {
  vars <- setdiff(intersect(vars, names(master)), names(listing))
  if (length(vars) == 0L || length(by) == 0L) {
    return(listing)
  }
  units <- as.data.frame(master)[c(by, vars)]
  unit_key <- make_group_key(units, by)
  keep <- !duplicated(unit_key)
  at <- match(make_group_key(listing, by), unit_key[keep])
  for (v in vars) {
    listing[[v]] <- units[[v]][keep][at]
  }
  listing
}

#' Weight a cohort's draw to the entire listing
#'
#' In an equal-probability draw of `n` from the `R` units left in a pool, each
#' unit of the listing has the probability `n / (R + U)`, with `U` the units
#' left out, so the stage's weight and population count are scaled by `(R + U) /
#' R`.
#' @noRd
cohort_reweight <- function(rows, pools) {
  if (is_null(pools)) {
    return(rows)
  }
  key <- make_group_key(rows, pools$vars)
  factor <- unname(pools$factor[key])
  if (anyNA(factor)) {
    abort_internal(
      c(
        "Internal error: a cohort drew rows in a pool without a unit count.",
        "i" = "Pools without a count: {.val {unique(key[is.na(factor)])}}."
      )
    )
  }
  for (col in c(".weight", paste0(c(".weight_", ".fpc_"), pools$stage))) {
    if (col %in% names(rows)) {
      rows[[col]] <- rows[[col]] * factor
    }
  }
  rows
}

#' Keep the rows of the hits an occasion opens in a listing that names hits
#'
#' A growing listing of a stage below a with-replacement stage has rows for
#' every hit of the master. The rows of hits of other panels are left out.
#' The rows of a hit the master does not have are kept, so the draw reports
#' them.
#' @noRd
occasion_listing_hits <- function(frames, master, view) {
  # A replay passes the call's frames as one list.
  nested <- length(frames) == 1L &&
    is.list(frames[[1L]]) &&
    !is.data.frame(frames[[1L]])
  inner <- if (nested) frames[[1L]] else frames
  if (length(inner) == 0L || !is.data.frame(inner[[1L]])) {
    return(frames)
  }
  listing <- inner[[1L]]
  hit_cols <- intersect(stage_columns(names(master), "draw"), names(listing))
  parents <- collect_ancestor_cluster_vars(
    get_design(master),
    min(remaining_stages(master))
  )
  keys <- c(parents, hit_cols)
  if (length(hit_cols) == 0L || !all(keys %in% names(listing))) {
    return(frames)
  }
  rows <- as.data.frame(listing)[keys]
  other <- vctrs::vec_in(rows, as.data.frame(master)[keys]) &
    !vctrs::vec_in(rows, as.data.frame(view)[keys])
  if (!any(other)) {
    return(frames)
  }
  inner[[1L]] <- listing[!other, , drop = FALSE]
  if (nested) list(inner) else inner
}

#' The master restricted to one occasion's units, as a sample in its own right
#'
#' Its integrity record is rebuilt for the rows it keeps, so the continuation
#' reads it as unmodified. It keeps the master's frame digest, which the
#' continuation extends with the occasion's later stages. The draws stay with the
#' master.
#' @noRd
occasion_draw_view <- function(master, keep) {
  data <- as.data.frame(master)[keep, , drop = FALSE]
  rownames(data) <- NULL
  design <- get_design(master)
  stages <- get_stages_executed(master)
  meta <- attr(master, "metadata")
  meta$per_occasion_draws <- NULL
  if (!is_null(meta$unit_columns)) {
    # Read on the entire master, so every cohort has the same columns.
    carry <- sample_unit_columns(master, design, max(stages))
    meta$unit_columns$vars <- carry$vars
    meta$unit_columns$judged <- union(carry$judged, names(data))
  }
  meta$frame_digest <- master_executed_digest(master)
  # The view is how one cohort is drawn, so the cohort guard lets it through.
  meta$cohort_view <- TRUE
  meta$integrity <- sample_integrity_record(data, design, stages)
  new_tbl_sample(
    data = data,
    design = design,
    stages_executed = stages,
    seed = attr(master, "seed"),
    metadata = meta
  )
}

#' Bind every occasion's rows into the completed sample
#'
#' Rows follow the master's order of their parent units. The sample is a
#' continuation of the master, and keeps each occasion's call, without its rows,
#' for the receipt. Its frame digest merges the occasions' digests.
#' @noRd
complete_occasion_draws <- function(master, draws) {
  design <- draws[[length(draws)]]$design
  executed <- get_stages_executed(master)
  stages <- sort(unique(c(executed, draws[[1]]$stages)))
  meta <- attr(master, "metadata")

  rows <- dplyr::bind_rows(lapply(draws, `[[`, "rows"))
  key_vars <- collect_ancestor_cluster_vars(design, max(executed) + 1L)
  key_vars <- intersect(key_vars, names(rows))
  if (length(key_vars) > 0L) {
    parent <- match(
      make_group_key(rows, key_vars),
      make_group_key(as.data.frame(master), key_vars)
    )
    rows <- rows[order(parent, seq_len(nrow(rows))), , drop = FALSE]
  }
  rownames(rows) <- NULL
  rows$.sample_id <- seq_len(nrow(rows))

  base <- master
  base_meta <- meta
  base_meta$per_occasion_draws <- NULL
  attr(base, "metadata") <- base_meta
  last <- draws[[length(draws)]]

  digest <- NULL
  prior <- master_executed_digest(master)
  parts <- lapply(draws, `[[`, "frame_digest")
  if (!is_null(prior) && !any(vapply(parts, is_null, logical(1)))) {
    digest <- tryCatch(
      {
        merged <- merge_occasion_draw_digests(prior, parts)
        # The locator of the completed rows, where the merged trace is
        # verified to follow them.
        merged$stages[[length(merged$stages)]] <- attach_sample_rows(
          merged$stages,
          design,
          rows
        )
        merged
      },
      error = function(e) {
        warn_samplyr(
          c(
            "The frame digest could not be extended for this continuation.",
            "i" = cli_literal(conditionMessage(e))
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }

  new_tbl_sample(
    data = rows,
    design = design,
    stages_executed = stages,
    seed = last$seed,
    metadata = list(
      n_selected = nrow(rows),
      executed_at = last$executed_at,
      panels = meta$panels,
      panel_assignment = sample_panel_record(master),
      frame_digest = digest,
      continued_from = continuation_parent_record(base),
      prev_phase = sample_prev_phase(master),
      execution_environment = last$execution_environment,
      integrity = sample_integrity_record(rows, design, stages),
      frame_schedule = last$frame_schedule,
      empty_parents = c(
        meta$empty_parents,
        unlist(lapply(draws, `[[`, "empty_parents"), recursive = FALSE)
      ),
      empty_pools = if (!is_null(meta$empty_pools)) {
        c(
          meta$empty_pools,
          unlist(lapply(draws, `[[`, "empty_pools"), recursive = FALSE)
        )
      },
      draw_seeds = draw_seeds(draws),
      per_occasion_draws = lapply(draws, function(d) {
        d$rows <- NULL
        d$design <- NULL
        d$frame_digest <- NULL
        d
      })
    )
  )
}

#' What an occasion's continuation added to the master's digest
#'
#' `NULL` when either digest is missing, so the completed sample has none.
#' @noRd
occasion_draw_digest_part <- function(prior, digest) {
  if (
    is_null(prior) ||
      is_null(digest) ||
      length(digest$stages) <= length(prior$stages)
  ) {
    return(NULL)
  }
  prior_ids <- vapply(prior$frames, function(f) f$frame_id, integer(1))
  list(
    frames = Filter(function(f) !f$frame_id %in% prior_ids, digest$frames),
    stages = digest$stages[-seq_along(prior$stages)]
  )
}

#' The seeds of the occasion draws a sample's rows come from
#'
#' A unit's rows come from the draw where its cohort opened, as of the occasion
#' the row belongs to, and permanent units from the draw that took them.
#' @noRd
occasion_draw_seeds <- function(draws, record, data, occasions) {
  if (length(draws) == 0L || is_null(record) || nrow(data) == 0L) {
    return(NULL)
  }
  drawn <- occasion_draws_drawn(draws)
  at <- row_occasions(data, record$schedule) %||%
    rep(occasions[[1L]], nrow(data))
  permanent <- panel_permanent_rows(data, record)
  used <- unlist(lapply(unique(at), function(t) {
    rows <- at == t & !permanent
    cohort_opening(record, data$.panel[rows], t)
  }))
  if (any(permanent)) {
    holds <- vapply(draws, function(d) isTRUE(d$permanent), logical(1))
    used <- c(used, drawn[holds])
  }
  draw_seeds(draws[drawn %in% used])
}

#' The seeds of some occasion draws, in the order of their occasions
#'
#' `integer(0)` when one of the draws ran without a seed, so no seed
#' reproduces the rows, and `NULL` for no draw.
#' @noRd
draw_seeds <- function(draws) {
  if (length(draws) == 0L) {
    return(NULL)
  }
  seeds <- lapply(draws[order(occasion_draws_drawn(draws))], `[[`, "seed")
  if (any(vapply(seeds, is_null, logical(1)))) {
    return(integer(0))
  }
  unique(as.integer(unlist(seeds)))
}

#' @noRd
occasion_active_panels <- function(record, occasion) {
  schedule <- record$schedule
  schedule$panel[schedule$occasion == occasion & schedule$active]
}

#' The occasions whose later stages must be drawn before the sample is complete
#'
#' An occasion with no unit in the master has nothing to draw.
#' @noRd
occasion_draws_required <- function(master, record) {
  occasions <- sort(unique(record$schedule$occasion))
  rotating <- master$.panel[!panel_permanent_rows(master, record)]
  occasions[vapply(
    occasions,
    function(w) {
      any(rotating %in% occasion_opening_panels(record, w))
    },
    logical(1)
  )]
}

#' The panels whose cohort opens at an occasion
#' @noRd
occasion_opening_panels <- function(record, occasion) {
  schedule <- record$schedule
  schedule$panel[
    schedule$occasion == occasion & schedule$active & schedule$visit %in% 1L
  ]
}

#' The occasion each panel's current cohort opened at, as of `occasion`
#' @noRd
cohort_opening <- function(record, panels, occasion) {
  schedule <- record$schedule
  opens <- schedule[
    schedule$active & schedule$visit %in% 1L & schedule$occasion <= occasion,
    c("panel", "occasion")
  ]
  last <- tapply(opens$occasion, opens$panel, max)
  as.integer(last[as.character(panels)])
}

#' Rows of the units in a permanent pool, active at every occasion
#' @noRd
panel_permanent_rows <- function(data, record) {
  permanent <- rep(FALSE, nrow(data))
  pools <- Filter(
    function(pool) identical(pool$activation, "permanent"),
    record$pools
  )
  if (length(pools) == 0L) {
    return(permanent)
  }
  keys <- make_group_key(as.data.frame(data), record$key_vars)
  for (pool in record_pool_rows(keys, pools, complete = FALSE)) {
    permanent[pool$rows] <- TRUE
  }
  permanent
}

#' Stop with an error for an ordinary continuation of a master whose
#' occasions are being drawn
#' @noRd
check_no_occasion_draws <- function(x, call = caller_env()) {
  drawn <- occasion_draws_drawn(occasion_draws(x))
  record <- sample_panel_record(x)
  if (
    length(remaining_stages(x)) > 0L &&
      length(drawn) == 0L &&
      !isTRUE(attr(x, "metadata")$cohort_view) &&
      schedule_has_cohorts(record$schedule)
  ) {
    abort_samplyr(
      c(
        "The schedule of this master opens several cohorts per panel, so its
         later stages are drawn one cohort at a time.",
        "i" = "Draw each cohort where it opens:
               {.code execute(master, listing, period = p, subround = s)}."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  if (length(drawn) == 0L || length(remaining_stages(x)) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The later stages of this master are being drawn one occasion at a time.",
      "x" = "Drawn so far: {occasion_phrase(drawn, record$schedule)}.",
      "i" = "Draw each remaining occasion with its listing:
             {.code execute(master, listing, period = p, subround = s)}."
    ),
    class = "samplyr_error_occasion_draws_in_progress",
    call = call
  )
}

#' The sample of an occasion whose later stages are drawn, before the master is
#' complete
#'
#' Its weights are exact. It is marked provisional, because the entire
#' master is the first phase of the two-phase variance of an occasion, and
#' the functions that require that phase reject it until the last occasion
#' is drawn.
#' @noRd
materialize_drawn_occasion <- function(
  master,
  record,
  occasion,
  active,
  remaining,
  execution_environment,
  call = caller_env()
) {
  check_lone_occasions_active(record, list(active), list(1L), call = call)
  source <- occasion_draw_source(
    master,
    record,
    occasion,
    remaining,
    call = call
  )
  build_occasion_sample(
    source = source,
    draws = occasion_draws(master),
    record = record,
    occasion = occasion,
    activation = activate_panels(source, record, active, call = call),
    schedule_digest = rlang::hash(record$schedule),
    execution_environment = execution_environment,
    # The digest describes the master at these stages, the occasion below.
    extra = list(
      provisional = TRUE,
      master_stages = get_stages_executed(master),
      realization = provisional_realization(master, source)
    ),
    digest = readable_digest(occasion_rows_digest(master, source))
  )
}

#' The realization read for a provisional occasion
#'
#' Its fingerprint describes its own rows, so two occasions of one master
#' cannot be matched by it. `master` identifies the master's first stages,
#' which are unchanged by later draws, and `draws` the draw of each row, by
#' the occasion it opened at. `history` contains every draw of the master the
#' occasion was read from. The units of a draw are numbered after those of
#' the draws before it, so the draws of one master never share a number,
#' while two draws made into separate copies of a master can.
#' @param rows The occasion's rows, or its source's.
#' @noRd
provisional_realization <- function(master, rows) {
  meta <- attr(master, "metadata")
  draws <- occasion_draws(master)
  read <- vapply(
    draws,
    function(d) {
      any(d$rows$.sample_id %in% rows$.sample_id)
    },
    logical(1)
  )
  history <- vapply(
    draws,
    function(d) {
      rlang::hash(list(
        seed = d$seed,
        executed_at = d$executed_at,
        rows = d$rows
      ))
    },
    character(1)
  )
  list(
    master = rlang::hash(list(
      integrity = meta$integrity,
      executed_at = meta$executed_at,
      seed = attr(master, "seed")
    )),
    draws = stats::setNames(
      history[read],
      vapply(draws[read], function(d) as.character(d$occasion), character(1))
    ),
    history = history
  )
}

#' The rows of an occasion, from the draws of its units' current cohorts
#'
#' Each active panel's units come from the draw where its current cohort
#' opened, and permanent units from the draw that selected them. An occasion
#' whose cohorts are not all drawn is rejected, with the occasions to draw
#' named.
#' @noRd
occasion_draw_source <- function(
  master,
  record,
  occasion,
  remaining,
  call = caller_env()
) {
  draws <- occasion_draws(master)
  drawn <- occasion_draws_drawn(draws)
  active <- occasion_active_panels(record, occasion)
  permanent <- panel_permanent_rows(master, record)
  present <- intersect(active, unique(master$.panel[!permanent]))
  needed <- sort(unique(cohort_opening(record, present, occasion)))
  missing <- setdiff(needed, drawn)
  holds <- vapply(draws, function(d) isTRUE(d$permanent), logical(1))
  if (any(permanent) && !any(holds) && length(missing) == 0L) {
    missing <- occasion
  }
  if (length(missing) > 0L) {
    abort_samplyr(
      c(
        "An occasion can be returned only once its later stages are drawn.",
        "x" = "The design has unexecuted stages: {remaining}.",
        "i" = if (length(drawn) > 0L) {
          "Drawn so far: {occasion_phrase(drawn, record$schedule)}."
        },
        "i" = "{.fn execute} returns
               {occasion_phrase(occasion, record$schedule)} from the units
               drawn at {occasion_phrase(needed, record$schedule)}. Draw
               {occasion_phrase(missing, record$schedule)} with its listing:
               {.code execute(master, listing, period = p, subround = s)}."
      ),
      class = "samplyr_error_occasion_incomplete_master",
      call = call
    )
  }

  parts <- lapply(draws, function(d) {
    rows <- d$rows
    stay <- panel_permanent_rows(rows, record)
    opened <- cohort_opening(record, rows$.panel, occasion)
    take <- (!stay & rows$.panel %in% active & opened %in% d$occasion) |
      (stay & isTRUE(d$permanent))
    rows[take, , drop = FALSE]
  })
  data <- dplyr::bind_rows(parts)
  rownames(data) <- NULL
  first <- draws[[1L]]
  stages <- sort(unique(c(get_stages_executed(master), first$stages)))
  meta <- attr(master, "metadata")

  # A primary unit empty in its cohort's draw has no row here, and it is
  # rejected at export only if the occasion keeps the draw's record of it.
  vars <- first$design$stages[[1L]]$clusters$vars
  units <- as.data.frame(master)
  opened <- cohort_opening(record, units$.panel, occasion)
  kept_records <- function(field) {
    unlist(
      lapply(draws, function(d) {
        read <- (!permanent &
          units$.panel %in% active &
          opened %in% d$occasion) |
          (permanent & isTRUE(d$permanent))
        keep_empty_parents(d[[field]], vars, units[read, , drop = FALSE])
      }),
      recursive = FALSE
    )
  }

  new_tbl_sample(
    data = data,
    design = first$design,
    stages_executed = stages,
    seed = first$seed,
    metadata = list(
      n_selected = nrow(data),
      executed_at = first$executed_at,
      panels = meta$panels,
      panel_assignment = sample_panel_record(master),
      execution_environment = first$execution_environment,
      integrity = sample_integrity_record(data, first$design, stages),
      empty_parents = kept_records("empty_parents"),
      empty_pools = if (!is_null(meta$empty_pools)) {
        kept_records("empty_pools") %||% list()
      }
    )
  )
}

#' Empty-parent records restricted to some primary units
#'
#' Keeps the parents whose primary unit is one of the rows of `units`, keyed
#' on `vars`, or with `inside = FALSE` the parents whose primary unit is not.
#' A unit drawn with replacement is matched by hit, on the rows of the record,
#' and a parent is kept while one of its rows is. A record without those keys
#' is kept in full.
#' @noRd
keep_empty_parents <- function(records, vars, units, inside = TRUE) {
  records <- lapply(records, function(r) {
    if (length(vars) == 0L || !all(vars %in% names(r$keys))) {
      return(r)
    }
    hits <- intersect(stage_columns(names(units), "draw"), names(r$rows))
    if (is_null(r$rows) || length(hits) == 0L) {
      at <- vctrs::vec_in(r$keys[vars], units[vars]) == inside
      r$keys <- vctrs::vec_slice(r$keys, at)
      r$N <- r$N[at]
      if (!is_null(r$rows)) {
        r$rows <- vctrs::vec_slice(
          r$rows,
          vctrs::vec_in(r$rows[vars], units[vars]) == inside
        )
      }
    } else {
      by <- c(vars, hits)
      r$rows <- vctrs::vec_slice(
        r$rows,
        vctrs::vec_in(r$rows[by], units[by]) == inside
      )
      at <- vctrs::vec_in(r$keys[vars], r$rows[vars])
      r$keys <- vctrs::vec_slice(r$keys, at)
      r$N <- r$N[at]
    }
    r$n <- nrow(r$keys)
    r
  })
  Filter(function(r) r$n > 0L, records)
}

#' How far a master's later stages are drawn, for print() and summary()
#'
#' `NULL` unless some occasions are drawn and the master is not complete.
#' @noRd
occasion_draws_progress <- function(x) {
  drawn <- occasion_draws_drawn(occasion_draws(x))
  later <- remaining_stages(x)
  if (length(drawn) == 0L || length(later) == 0L) {
    return(NULL)
  }
  record <- sample_panel_record(x)
  stages <- paste0(
    "stage",
    if (length(later) > 1L) "s",
    " ",
    paste(later, collapse = ", ")
  )
  if (!identical(record$certainty, "assigned")) {
    return(paste0(stages, " at ", occasion_phrase(drawn, record$schedule)))
  }
  k <- as.integer(record$panels)
  paste0(
    stages,
    " in ",
    length(drawn),
    " of ",
    k,
    " subrounds (",
    paste(sort(drawn), collapse = ", "),
    ")"
  )
}
