## Panel assignment

# Random fixed quotas within ordered blocks. Certainty units stay permanent.

#' Normalize the `panels` argument to a count and an optional schedule
#'
#' @return `NULL`, or a list with `k`, `r_min`, `block_size`, `schedule`,
#'   `stage`, `small_pool`, and `from_plan` for an `svyplan_schedule`
#'   (read by `resolve_small_pools()`).
#' @noRd
normalize_panel_input <- function(
  panels,
  panel_stage = NULL,
  small_pool = NULL,
  call = caller_env()
) {
  if (is_null(panels)) {
    check_small_pool_applicable(
      small_pool,
      has_schedule = FALSE,
      has_panels = FALSE,
      call = call
    )
    check_panel_stage_applicable(panel_stage, call = call)
    return(NULL)
  }
  stage <- normalize_panel_stage(panel_stage, call = call)
  if (is_svyplan_schedule(panels)) {
    return(normalize_plan_panels(
      panels,
      stage = stage,
      small_pool = small_pool,
      call = call
    ))
  }
  if (inherits(panels, "samplyr_subrounds")) {
    return(normalize_subrounds(panels, stage, small_pool, call = call))
  }
  if (is.data.frame(panels)) {
    spec <- normalize_panel_schedule(panels, call = call)
    spec$small_pool <- normalize_small_pool(small_pool, call = call)
    spec$stage <- stage
    return(spec)
  }
  # Several counts read as issued and reserve sizes, which panels are not.
  if (is.numeric(panels) && length(panels) > 1L) {
    abort_samplyr(
      c(
        "{.arg panels} takes one count, the number of equal random panels,
         not {length(panels)} sizes.",
        "i" = "To hold part of the sample back, split it into panels and
               activate the held panels in a later occasion through a rotation
               schedule, as {.help execute} describes."
      ),
      class = "samplyr_error_panel_count",
      call = call
    )
  }
  if (
    !is.numeric(panels) ||
      length(panels) != 1 ||
      !is_integerish_numeric(panels) ||
      panels < 2 ||
      panels > .Machine$integer.max
  ) {
    abort_samplyr(
      c(
        "{.arg panels} must be a single integer >= 2, a rotation schedule, or
         {.fn subrounds}.",
        "i" = "One panel is no partition, so there is nothing to rotate."
      ),
      class = "samplyr_error_panel_count",
      call = call
    )
  }
  k <- as.integer(round(panels))
  check_small_pool_applicable(
    small_pool,
    has_schedule = FALSE,
    has_panels = TRUE,
    call = call
  )
  list(
    k = k,
    r_min = 1L,
    block_size = panel_block_size(k, 1L),
    schedule = NULL,
    small_pool = NULL,
    stage = stage
  )
}

#' Periods as a schedule: period `p` is active at occasion `p` only
#'
#' The schedule gives every period an occasion of its own, and `certainty =
#' "assigned"` keeps certainty units in their stratum's pool, so each unit
#' belongs to one period.
#' @noRd
normalize_subrounds <- function(split, stage, small_pool, call = caller_env()) {
  policy <- normalize_small_pool(small_pool, call = call)
  if (identical(policy, "permanent")) {
    abort_samplyr(
      c(
        "{.arg small_pool} cannot be {.val permanent} with {.fn subrounds}.",
        "i" = "A unit active in every subround is visited in each of them,
               and subrounds are visited once.",
        "i" = "Give each stratum at least as many units as subrounds, or use
               fewer subrounds."
      ),
      class = "samplyr_error_subrounds_small_pool",
      call = call
    )
  }
  k <- split$k
  spec <- normalize_panel_schedule(
    data.frame(panel = seq_len(k), period = 1L, subround = seq_len(k)),
    call = call
  )
  # Every subround needs a unit of each pool, so no rotation groups.
  spec$reporting <- NULL
  spec$small_pool <- policy
  spec$stage <- stage
  spec$certainty <- "assigned"
  spec
}

#' Translate the startup partition from a planning schedule
#' @noRd
normalize_plan_panels <- function(
  plan,
  stage,
  small_pool,
  call = caller_env()
) {
  check_svyplan_schedule(plan, "panels", call = call)
  policy <- normalize_small_pool(small_pool, call = call)
  if (identical(policy, "permanent")) {
    abort_samplyr(
      c(
        "{.arg small_pool} cannot be {.val permanent} with an
         {.cls svyplan_schedule}.",
        "i" = "The planning schedule describes a rotating cohort life.
               Permanent activation has a different overlap contract."
      ),
      class = "samplyr_error_plan_small_pool",
      call = call
    )
  }

  expected <- plan$panel_parameters
  if (identical(expected$k, 1L)) {
    check_small_pool_applicable(
      small_pool,
      has_schedule = FALSE,
      has_panels = FALSE,
      call = call
    )
    check_panel_stage_applicable(stage, call = call)
    return(NULL)
  }

  startup <- plan$schedule[plan$schedule$selection == "startup", ]
  tail <- plan$tail_commitments[
    plan$tail_commitments$selection == "startup",
    ,
    drop = FALSE
  ]
  # The plan's wave is the place in the rotation pattern, not a time.
  tail$active <- rep(TRUE, nrow(tail))
  cols <- c("panel", "period", "subround", "active", "visit")
  startup <- rbind(startup[cols], tail[cols])
  order <- svyplan_draw_occasions(plan, startup)
  startup <- startup[order <= max(order[startup$active]), cols]
  spec <- normalize_panel_schedule(startup, min_panels = 1L, call = call)
  same <- identical(spec$k, expected$k) &&
    identical(spec$r_min, expected$r_min) &&
    identical(spec$block_size, expected$block_width)
  if (!same) {
    abort_samplyr(
      "The {.cls svyplan_schedule} panel parameters do not match its startup schedule.",
      class = "samplyr_error_svyplan_schedule",
      call = call
    )
  }
  spec$small_pool <- "error"
  spec$stage <- stage
  spec$from_plan <- TRUE
  spec
}

#' Which stage owns the panel assignment
#'
#' A stage number, since labels are optional and need not be unique. `NULL`
#' means the first executed stage.
#' @noRd
normalize_panel_stage <- function(panel_stage, call = caller_env()) {
  if (is_null(panel_stage)) {
    return(NULL)
  }
  ok <- is.numeric(panel_stage) &&
    length(panel_stage) == 1L &&
    is_integerish_numeric(panel_stage) &&
    panel_stage >= 1
  if (!ok) {
    abort_samplyr(
      c(
        "{.arg panel_stage} must be a single stage number of 1 or more.",
        "i" = "It names the stage whose selected units are assigned to
               panels, and every later stage inherits the assignment."
      ),
      class = "samplyr_error_panel_stage_value",
      call = call
    )
  }
  as.integer(round(panel_stage))
}

#' @noRd
check_panel_stage_applicable <- function(panel_stage, call = caller_env()) {
  if (is_null(panel_stage)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg panel_stage} names the stage that assigns panels.",
      "x" = "No {.arg panels} was supplied, so nothing is assigned.",
      "i" = "Supply {.arg panels} as a count or a rotation schedule, or drop
             {.arg panel_stage}."
    ),
    class = "samplyr_error_panel_stage_not_applicable",
    call = call
  )
}

#' Resolve the assignment stage against the execution about to run
#'
#' Checked against the resolved schedule, not the design, so a partial
#' execution that stops before the named stage is refused.
#' @noRd
resolve_panel_stage <- function(spec, executed, design, call = caller_env()) {
  if (is_null(spec)) {
    return(spec)
  }
  if (is_null(spec$stage)) {
    check_panel_stage_reserve(executed[1], design, call = call)
    return(spec)
  }
  stage <- spec$stage
  if (!stage %in% executed) {
    n_stages <- length(design$stages)
    abort_samplyr(
      c(
        "{.arg panel_stage} must name a stage this execution completes.",
        "x" = if (stage > n_stages) {
          "Stage {stage} was named, and the design has {n_stages} stage{?s}."
        } else {
          "Stage {stage} was named, and this execution covers
           {cli::qty(length(executed))}stage{?s} {executed}."
        },
        "i" = "Panels are assigned from the units a stage selected, so the
               stage has to have been drawn."
      ),
      class = "samplyr_error_panel_stage_unexecuted",
      call = call
    )
  }
  check_panel_stage_reserve(stage, design, call = call)
  spec
}

#' Refuse panels assigned at the stage that holds a reserve
#'
#' A panel would split a pool's list, so the release order no longer runs
#' within one work list. Panels at the other stages leave the list whole.
#' @noRd
check_panel_stage_reserve <- function(stage, design, call = caller_env()) {
  if (is.na(stage) || is_null(design$stages[[stage]]$draw_spec$reserve)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Panels cannot be assigned at stage {stage}, which holds a
       {.arg reserve}.",
      "i" = "Assign them at another stage with {.arg panel_stage}."
    ),
    class = "samplyr_error_panel_stage_reserve",
    call = call
  )
}

#' The small-pool policy, and where it does and does not apply
#'
#' An occasion activating `r` of `k` panels takes nothing from a pool of `m`
#' units exactly when `m <= k - r`. The policy governs only that case, and
#' only with a schedule, since a scalar `panels` has no `r_min`.
#' @noRd
normalize_small_pool <- function(small_pool, call = caller_env()) {
  if (is_null(small_pool)) {
    return("error")
  }
  if (
    !is.character(small_pool) ||
      length(small_pool) != 1L ||
      !small_pool %in% c("error", "permanent")
  ) {
    abort_samplyr(
      c(
        "{.arg small_pool} must be {.val error} or {.val permanent}.",
        "i" = "{.val error} refuses an assignment whose schedule would leave
               a pool with no active unit. {.val permanent} activates such a
               pool at every occasion instead."
      ),
      class = "samplyr_error_small_pool_value",
      call = call
    )
  }
  small_pool
}

#' @noRd
check_small_pool_applicable <- function(
  small_pool,
  has_schedule,
  has_panels,
  call = caller_env()
) {
  if (is_null(small_pool)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg small_pool} is a policy for a rotation schedule.",
      "x" = if (has_panels) {
        "{.arg panels} is a panel count, which declares no occasion activation."
      } else {
        "No {.arg panels} was supplied."
      },
      "i" = "Supply a schedule with {.field panel}, {.field period} and
             optionally {.field active} columns, or drop
             {.arg small_pool}."
    ),
    class = "samplyr_error_small_pool_not_applicable",
    call = call
  )
}

#' Validate and normalize a rotation schedule
#'
#' The stored form is always the complete panel-by-occasion grid, with each
#' occasion's `period` and `subround`. The grid numbers occasions in
#' `occasion`.
#' @noRd
normalize_panel_schedule <- function(
  schedule,
  min_panels = 2L,
  call = caller_env()
) {
  subject <- schedule_subject("panels")
  check_schedule_columns(
    schedule,
    subject,
    extra = c(
      "i" = "An {.field active} column is optional: without it every
                     row given is active, and every combination left out is
                     not."
    ),
    call = call
  )

  panel <- schedule$panel
  active <- schedule_active_column(schedule, subject, call = call)
  check_schedule_integers(panel, "panel", call = call)
  panel <- as.integer(panel)
  occasions <- schedule_occasions(schedule, subject, call = call)
  occasion <- occasions$occasion
  pairs <- occasions$pairs

  key <- paste(panel, occasion, sep = "|")
  if (anyDuplicated(key) > 0L && "wave" %in% names(schedule)) {
    abort_samplyr(
      c(
        "{subject$upper} may declare each panel once per period and
         subround.",
        "x" = "It repeats a {.field panel}, {.field period} and
               {.field subround}, and has a {.field wave} column, so it may
               hold several waves per period.",
        "i" = "Name each occasion of a period by its {.field subround}."
      ),
      class = "samplyr_error_schedule_duplicates",
      call = call
    )
  }
  check_schedule_duplicates(
    key,
    subject,
    declares = "each panel once per period and subround",
    combination = cli::format_inline(
      "{.field panel}-{.field period}-{.field subround}"
    ),
    call = call
  )

  k <- max(panel)
  n_occasions <- nrow(pairs)
  check_schedule_contiguous(panel, k, "panel", call = call)
  if (k < min_panels) {
    abort_samplyr(
      "{subject$upper} must declare at least {min_panels} panels.",
      class = "samplyr_error_schedule_size",
      call = call
    )
  }

  grid <- expand.grid(
    panel = seq_len(k),
    occasion = seq_len(n_occasions),
    KEEP.OUT.ATTRS = FALSE
  )
  grid <- grid[order(grid$occasion, grid$panel), c("occasion", "panel")]
  rownames(grid) <- NULL
  grid$active <- schedule_grid_active(
    paste(grid$panel, grid$occasion, sep = "|"),
    key,
    active
  )

  per_occasion <- check_schedule_idle_occasions(
    grid$active,
    grid$occasion,
    headline = "Every declared occasion must activate at least one panel.",
    detail = "No panel is active at {idle}.",
    describe = function(idle) pair_phrase(pairs, idle),
    call = call
  )
  grid$period <- pairs$period[grid$occasion]
  grid$subround <- pairs$subround[grid$occasion]
  grid$visit <- schedule_grid_visit(grid, schedule, key, call = call)
  check_schedule_cohort(grid, schedule, key, call = call)

  r_min <- min(per_occasion)
  list(
    k = k,
    r_min = r_min,
    block_size = panel_block_size(k, r_min),
    schedule = grid,
    reporting = schedule_period_groups(grid)
  )
}

#' The occasions of a normalized grid, one row each in order
#' @noRd
grid_pairs <- function(grid) {
  first <- !duplicated(grid$occasion)
  pairs <- grid[first, c("occasion", "period", "subround")]
  pairs[order(pairs$occasion), c("period", "subround")]
}

#' Name occasions by their period and subround
#'
#' A period whose every subround is named prints as the period, so a
#' schedule without subrounds names its periods only. The others print their
#' subrounds, as in "period 2 subrounds 1 and 2".
#' @param pairs One row per occasion, with `period` and `subround`.
#' @param occasion Occasion numbers.
#' @noRd
pair_phrase <- function(pairs, occasion) {
  occasion <- sort(unique(occasion))
  period <- pairs$period[occasion]
  subround <- pairs$subround[occasion]
  periods <- unique(period)
  whole <- vapply(
    periods,
    function(p) {
      sum(period == p) == sum(pairs$period == p)
    },
    logical(1)
  )
  if (all(whole)) {
    return(paste(
      if (length(periods) == 1L) "period" else "periods",
      occasion_span(periods)
    ))
  }
  pieces <- vapply(
    seq_along(periods),
    function(i) {
      if (whole[i]) {
        return(paste("period", periods[i]))
      }
      s <- subround[period == periods[i]]
      paste(
        "period",
        periods[i],
        if (length(s) == 1L) {
          "subround"
        } else {
          "subrounds"
        },
        occasion_span(s)
      )
    },
    character(1)
  )
  n <- length(pieces)
  if (n == 1L) {
    return(pieces)
  }
  # A comma keeps "subrounds 2 and 3, and period 2" readable.
  last <- if (any(grepl(" and ", pieces, fixed = TRUE))) ", and " else " and "
  paste0(paste(pieces[-n], collapse = ", "), last, pieces[n])
}

#' Rotation groups of a schedule with subrounds
#'
#' Panels with the same visits in every period form a group, since the
#' schedule tells them apart only by their subround. A pool reaches every
#' period once it holds more units than the groups the leanest period leaves
#' inactive.
#' @return `NULL` when every period is one occasion, else `group` and
#'   `subround` per panel, `groups`, the number of groups, and `threshold`,
#'   the largest pool size that can miss a period.
#' @noRd
schedule_period_groups <- function(grid) {
  if (!schedule_has_subrounds(grid)) {
    return(NULL)
  }
  k <- max(grid$panel)
  active <- grid[grid$active, , drop = FALSE]
  active <- active[order(active$panel, active$occasion), , drop = FALSE]
  by_panel <- split(active, factor(active$panel, levels = seq_len(k)))

  signature <- vapply(
    by_panel,
    function(rows) {
      paste(rows$period, rows$visit, sep = ":", collapse = " ")
    },
    character(1),
    USE.NAMES = FALSE
  )
  group <- match(signature, unique(signature))
  subround <- vapply(
    by_panel,
    function(rows) {
      if (nrow(rows) == 0L) 1L else rows$subround[1L]
    },
    integer(1),
    USE.NAMES = FALSE
  )

  live <- vapply(
    split(group[active$panel], active$period),
    function(g) length(unique(g)),
    integer(1)
  )
  list(
    group = group,
    subround = subround,
    groups = max(group),
    threshold = max(group) - min(live)
  )
}

#' Does a schedule split some period into several occasions?
#'
#' A schedule is a data frame in memory and a list of rows as read from
#' JSON.
#' @noRd
schedule_has_subrounds <- function(schedule) {
  subround <- if (is.data.frame(schedule)) {
    schedule$subround
  } else if (is.list(schedule)) {
    unlist(lapply(schedule, function(row) if (is.list(row)) row$subround))
  }
  length(subround) > 0L && any(subround > 1L, na.rm = TRUE)
}

#' The visit number of every grid cell, given or counted
#'
#' A cohort opens where `visit` is 1, and its units are kept until the next
#' opening. Without the column each panel has one cohort, opened at its
#' first active occasion, and visits count its active occasions.
#' @noRd
schedule_grid_visit <- function(grid, schedule, key, call = caller_env()) {
  if (!"visit" %in% names(schedule)) {
    return(counted_visits(grid))
  }
  given <- schedule$visit
  ok <- (is.numeric(given) || all(is.na(given))) &&
    all(
      is.na(given) |
        (is_integerish_numeric(given[!is.na(given)]) &
          given >= 1)
    )
  if (!ok) {
    abort_samplyr(
      c(
        "{.field visit} must hold whole numbers of 1 or more, or {.val NA}.",
        "i" = "It numbers a panel's interviews within a cohort, and a cohort
               opens where it is 1."
      ),
      class = "samplyr_error_schedule_visit",
      call = call
    )
  }
  at <- match(paste(grid$panel, grid$occasion, sep = "|"), key)
  visit <- as.integer(given[at])

  bad <- which(grid$active != !is.na(visit))
  if (length(bad) > 0L) {
    b <- bad[1L]
    abort_samplyr(
      c(
        "{.field visit} must be given exactly where a panel is active.",
        "x" = "Panel {grid$panel[b]} at
               {pair_phrase(grid_pairs(grid), grid$occasion[b])} is
               {if (grid$active[b]) \"active with no visit\" else
               \"inactive with a visit\"}."
      ),
      class = "samplyr_error_schedule_visit",
      call = call
    )
  }

  for (p in unique(grid$panel)) {
    rows <- which(grid$panel == p & grid$active)
    if (length(rows) == 0L) {
      # A panel never active has no visit to number.
      next
    }
    rows <- rows[order(grid$occasion[rows])]
    v <- visit[rows]
    step <- v[-1L] == v[-length(v)] + 1L | v[-1L] == 1L
    if (v[1L] != 1L || !all(step)) {
      b <- rows[if (v[1L] != 1L) 1L else which(!step)[1L] + 1L]
      abort_samplyr(
        c(
          "{.field visit} must start at 1 and rise by one at each active
           occasion of a cohort.",
          "x" = "Panel {p} has visit {visit[b]} at
                 {pair_phrase(grid_pairs(grid), grid$occasion[b])}.",
          "i" = "A visit of 1 after the first opens a new cohort, where the
                 panel's later stages are drawn again."
        ),
        class = "samplyr_error_schedule_visit",
        call = call
      )
    }
  }
  visit
}

#' Refuse a cohort column that disagrees with the visits
#'
#' The cohort is read from `visit`, so a `cohort` column only restates it.
#' Within a panel it must change exactly where a visit of 1 opens a new
#' cohort. Inactive rows carry no cohort and are not read.
#' @noRd
check_schedule_cohort <- function(grid, schedule, key, call = caller_env()) {
  if (!"cohort" %in% names(schedule)) {
    return(invisible(NULL))
  }
  at <- match(paste(grid$panel, grid$occasion, sep = "|"), key)
  cohort <- schedule$cohort[at]
  pairs <- grid_pairs(grid)
  for (p in unique(grid$panel)) {
    rows <- which(grid$panel == p & grid$active)
    rows <- rows[order(grid$occasion[rows])]
    given <- cohort[rows]
    visit <- grid$visit[rows]
    missing <- is.na(given)
    changed <- c(TRUE, given[-1L] != given[-length(given)])
    bad <- which(missing | changed != (visit == 1L))
    if (length(bad) == 0L) {
      next
    }
    b <- bad[1L]
    where <- pair_phrase(pairs, grid$occasion[rows[b]])
    detail <- if (missing[b]) {
      "Panel {p} has no {.field cohort} at {where}, where it is active."
    } else if (changed[b]) {
      "Panel {p} changes from cohort {given[b - 1L]} to {given[b]} at
       {where}, at visit {visit[b]}."
    } else {
      "Panel {p} keeps cohort {given[b]} at {where}, where its visit
       restarts at 1."
    }
    abort_samplyr(
      c(
        "{.field cohort} must change exactly where {.field visit} is 1.",
        "x" = detail,
        "i" = "A cohort opens where {.field visit} is 1 and lasts until the
               next opening. Without {.field visit}, each panel has one
               cohort."
      ),
      class = "samplyr_error_schedule_visit",
      call = call
    )
  }
  invisible(NULL)
}

#' A schedule with cohorts redraws the stages below its panels
#'
#' Each cohort draws them at the occasion it opens, from that occasion's listing, so
#' a design with nothing below the panels has nothing to redraw, and drawing
#' those stages in the assigning call would give every cohort the same units.
#' @param executed The stages drawn once this call ends.
#' @noRd
check_cohort_stages <- function(
  spec,
  design,
  assignment_stage,
  executed,
  call = caller_env()
) {
  if (is_null(spec) || !schedule_has_cohorts(spec$schedule)) {
    return(invisible(NULL))
  }
  n_stages <- length(design$stages)
  if (assignment_stage >= n_stages) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel needs a stage below
         the panels.",
        "x" = "The panels are assigned at stage {assignment_stage}, the last
               stage of the design.",
        "i" = "A cohort draws new units under its panel's units, at the occasion
               it opens. Without {.field visit}, each panel keeps its units
               for its whole life."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  # Its master never completes, and an occasion exports no reserve.
  listed <- which(vapply(
    design$stages,
    function(stage) {
      !is_null(stage$draw_spec$reserve)
    },
    logical(1)
  ))
  if (length(listed) > 0L) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel cannot take a
         reserve.",
        "x" = "{cli::qty(length(listed))}Stage{?s} {listed}
               {cli::qty(length(listed))}draw{?s/} a {.arg reserve}.",
        "i" = "Each cohort draws again, so the master is never complete and
               cannot be settled and exported as a whole, and an occasion cannot
               export a reserve.",
        "i" = "Without {.field visit}, each panel keeps its units for its
               whole life, and the completed master settles and exports."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  # A new cohort leaves out the units drawn before, and its weights reach
  # the whole listing only for an equal-probability draw of named units.
  cohort_stage <- design$stages[[assignment_stage + 1L]]
  method <- cohort_stage$draw_spec$method
  if (
    is_null(cohort_stage$clusters) ||
      !method %in% c("srswor", "systematic")
  ) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel needs the stage
         below the panels to draw named units with equal probabilities.",
        "x" = if (is_null(cohort_stage$clusters)) {
          "Stage {assignment_stage + 1L} names no units with
           {.fn cluster_by}."
        } else {
          "Stage {assignment_stage + 1L} draws by {.val {method}}."
        },
        "i" = "A new cohort leaves out the units earlier cohorts drew, and
               its weights count those units back only when every unit of the
               listing had the same chance: {.val srswor} or
               {.val systematic}, with {.fn cluster_by} naming the units."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  below <- executed[executed > assignment_stage]
  if (length(below) > 0L) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel draws the stages
         below the panels one cohort at a time.",
        "x" = "This call also draws {cli::qty(length(below))}stage{?s}
               {below}.",
        "i" = "Execute through stage {assignment_stage} now, then draw each
               cohort where it opens:
               {.code execute(master, listing, period = p, subround = s)}."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  invisible(NULL)
}

#' Visits of a schedule with one cohort per panel
#' @noRd
counted_visits <- function(grid) {
  visit <- rep(NA_integer_, nrow(grid))
  for (p in unique(grid$panel)) {
    rows <- which(grid$panel == p & grid$active)
    rows <- rows[order(grid$occasion[rows])]
    visit[rows] <- seq_along(rows)
  }
  visit
}

#' Does a schedule open more than one cohort in some panel?
#' @noRd
schedule_has_cohorts <- function(schedule) {
  if (is_null(schedule$visit)) {
    return(FALSE)
  }
  opens <- schedule$active & schedule$visit %in% 1L
  any(tabulate(schedule$panel[opens]) > 1L)
}

## Shared schedule validation

# Master and program schedules share the same table checks.

#' The phrase the two schedule paths differ on, in the forms a message needs
#'
#' Both cases are prebuilt because the phrase is already cli-formatted, so
#' its first character cannot be capitalized reliably.
#' @noRd
schedule_subject <- function(arg) {
  if (identical(arg, "panels")) {
    list(
      arg = "panels",
      lower = cli::format_inline("a {.arg panels} schedule"),
      upper = cli::format_inline("A {.arg panels} schedule")
    )
  } else {
    list(
      arg = "schedule",
      lower = "a program schedule",
      upper = "A program schedule"
    )
  }
}

#' The table shape both schedules need before any column is read
#' @noRd
check_schedule_columns <- function(
  schedule,
  subject,
  extra = NULL,
  call = caller_env()
) {
  if (!is.data.frame(schedule)) {
    abort_samplyr(
      "{.arg {subject$arg}} must be a data frame.",
      class = "samplyr_error_schedule_columns",
      call = call
    )
  }
  if (!"period" %in% names(schedule) && "wave" %in% names(schedule)) {
    abort_samplyr(
      c(
        "A schedule indexes time by {.field period} and an optional
         {.field subround}.",
        "x" = "{subject$upper} has a {.field wave} column and no
               {.field period}.",
        "i" = "{.field wave} in an svyplan schedule is the place of an
               interview in the rotation pattern, not a time. Select
               {.field period} and {.field subround} instead."
      ),
      class = "samplyr_error_schedule_columns",
      call = call
    )
  }
  missing <- setdiff(c("panel", "period"), names(schedule))
  if (length(missing) > 0) {
    abort_samplyr(
      c(
        "{subject$upper} needs a {.field panel} and a {.field period}
         column.",
        "x" = "Missing: {.field {missing}}.",
        extra
      ),
      class = "samplyr_error_schedule_columns",
      call = call
    )
  }
  invisible(NULL)
}

#' The occasions a schedule's rows name
#'
#' An occasion is one `(period, subround)` pair, and occasions are numbered
#' in the order of their pairs. `subround` is 1 where the column is absent.
#' Periods number from 1 without gaps, and so do the subrounds of each
#' period, which may differ in number.
#' @return A list with `occasion`, the occasion of each row, and `pairs`, a
#'   data frame of `period` and `subround` with one row per occasion in
#'   order.
#' @noRd
schedule_occasions <- function(schedule, subject, call = caller_env()) {
  period <- schedule$period
  check_schedule_integers(period, "period", subject$arg, call = call)
  period <- as.integer(period)
  subround <- if ("subround" %in% names(schedule)) {
    check_schedule_integers(
      schedule$subround,
      "subround",
      subject$arg,
      call = call
    )
    as.integer(schedule$subround)
  } else {
    rep(1L, length(period))
  }
  check_schedule_contiguous(
    period,
    max(period),
    "period",
    subject$arg,
    call = call
  )
  for (p in sort(unique(period))) {
    top <- max(subround[period == p])
    gaps <- setdiff(seq_len(top), subround[period == p])
    if (length(gaps) > 0L) {
      abort_samplyr(
        c(
          "{subject$upper} must number the {.field subround} values of each
           period from 1 without gaps.",
          "x" = "Period {p} declares subrounds up to {top}, but misses
                 {gaps}."
        ),
        class = "samplyr_error_schedule_gap",
        call = call
      )
    }
  }
  key <- unique(data.frame(period = period, subround = subround))
  key <- key[order(key$period, key$subround), , drop = FALSE]
  rownames(key) <- NULL
  list(
    occasion = match(paste(period, subround), paste(key$period, key$subround)),
    pairs = key
  )
}

#' The optional `active` column, defaulted and checked
#'
#' Absent means every row given is active.
#' @noRd
schedule_active_column <- function(schedule, subject, call = caller_env()) {
  active <- if ("active" %in% names(schedule)) {
    schedule$active
  } else {
    return(rep(TRUE, nrow(schedule)))
  }
  if (!is.logical(active) || anyNA(active)) {
    abort_samplyr(
      "The {.field active} column of {subject$lower} must be logical and
       complete.",
      class = "samplyr_error_schedule_active",
      call = call
    )
  }
  active
}

#' A combination declared twice is a mistake, not a re-statement
#'
#' `combination` names the key, panel-occasion or selection-panel-occasion.
#' @noRd
check_schedule_duplicates <- function(
  key,
  subject,
  declares,
  combination,
  call = caller_env()
) {
  if (anyDuplicated(key) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{subject$upper} may declare {declares}.",
      "x" = "It repeats at least one {combination} combination."
    ),
    class = "samplyr_error_schedule_duplicates",
    call = call
  )
}

#' Fill a completed grid's activity from the rows the caller declared
#' @noRd
schedule_grid_active <- function(grid_key, input_key, active) {
  at <- match(grid_key, input_key)
  !is.na(at) & active[at]
}

#' No declared occasion may be empty
#'
#' @return The count active at each occasion, which is `r_min` for a master.
#' @noRd
check_schedule_idle_occasions <- function(
  active,
  occasion,
  headline,
  detail,
  extra = NULL,
  describe = identity,
  call = caller_env()
) {
  per_occasion <- vapply(split(active, occasion), sum, integer(1))
  if (any(per_occasion == 0L)) {
    idle <- describe(as.integer(names(per_occasion)[per_occasion == 0L]))
    abort_samplyr(
      c(headline, "x" = detail, extra),
      class = "samplyr_error_schedule_idle_occasion",
      call = call
    )
  }
  per_occasion
}

#' Shared by the draw-time and program schedule paths, which differ only in
#' which argument carried the schedule.
#' @noRd
check_schedule_integers <- function(
  x,
  name,
  arg = "panels",
  call = caller_env()
) {
  ok <- is.numeric(x) &&
    !anyNA(x) &&
    is_integerish_numeric(x) &&
    all(x >= 1)
  if (!ok) {
    abort_samplyr(
      "The {.field {name}} column of a {.arg {arg}} schedule must hold
       complete integers of 1 or more.",
      class = "samplyr_error_schedule_values",
      call = call
    )
  }
  invisible(NULL)
}

#' @noRd
check_schedule_contiguous <- function(
  x,
  top,
  name,
  arg = "panels",
  call = caller_env()
) {
  gaps <- setdiff(seq_len(top), unique(x))
  if (length(gaps) > 0) {
    abort_samplyr(
      c(
        "A {.arg {arg}} schedule must number its {.field {name}} values
         from 1 without gaps.",
        "x" = "Declared up to {top}, but missing: {gaps}."
      ),
      class = "samplyr_error_schedule_gap",
      call = call
    )
  }
  invisible(NULL)
}

#' Block size for a pool
#'
#' Large enough that the `r_min` panels of the leanest occasion take two units
#' per block, the smallest take with a within-block variance estimate.
#' @noRd
panel_block_size <- function(k, r_min) {
  as.integer(k * ceiling(2 / r_min))
}

#' Everything one stage contributes to a panel assignment
#'
#' Unit identity, pool variables, certainty column, control order, multi-hit
#' status and unit label, resolved together so they stay consistent.
#' @param stage_num The assignment stage, an index into `design$stages`.
#' @param sample The realized sample, read for the identity columns.
#' @noRd
panel_assignment_context <- function(
  design,
  stage_num,
  sample,
  call = caller_env()
) {
  spec <- design$stages[[stage_num]]
  draw_col <- paste0(".draw_", stage_num)
  # With-replacement panel units need draw IDs.
  multi_hit <- is_multi_hit_method(spec$draw_spec)
  if (multi_hit && !draw_col %in% names(sample)) {
    abort_panel_missing_identity(
      stage_num,
      draw_col,
      occurrence = TRUE,
      call = call
    )
  }
  clustered <- !is_null(spec$clusters)
  ancestors <- collect_ancestor_occurrence_vars(
    design,
    stage_num,
    sample,
    call = call
  )

  context <- list(
    stage_num = stage_num,
    stage_spec = spec,
    clustered = clustered,
    multi_hit = multi_hit,
    ancestor_vars = ancestors,
    # Qualify restarted draw indices by strata.
    key_vars = if (clustered) {
      unique(c(
        ancestors,
        spec$strata$vars,
        spec$clusters$vars,
        if (multi_hit) draw_col
      ))
    } else {
      ".sample_id"
    },
    pool_vars = unique(c(ancestors, spec$strata$vars)),
    certainty_col = paste0(".certainty_", stage_num),
    control = spec$draw_spec$control,
    unit = if (multi_hit) {
      "occurrence"
    } else if (clustered) {
      "cluster"
    } else {
      "element"
    }
  )

  missing <- setdiff(
    c(context$key_vars, context$pool_vars),
    names(sample)
  )
  if (length(missing) > 0) {
    abort_panel_missing_identity(
      stage_num,
      missing,
      occurrence = FALSE,
      call = call
    )
  }
  context
}

#' Assignment-stage units with no row left, from the records of empty parents
#'
#' A later stage that found a unit's descendants empty leaves it out of the
#' sample, so the assignment would split the rest of its pool as if it were
#' never drawn. One row per unit, from the recorded rows of the stage above
#' the empty one.
#' @noRd
vanished_assignment_units <- function(records, sample, context) {
  key_vars <- context$key_vars
  rows <- lapply(records, function(r) {
    if (
      r$stage <= context$stage_num ||
        is_null(r$rows) ||
        !all(key_vars %in% names(r$rows))
    ) {
      return(NULL)
    }
    r$rows
  })
  rows <- vctrs::vec_rbind(!!!Filter(Negate(is_null), rows))
  if (is_null(rows) || nrow(rows) == 0L) {
    return(sample[0, , drop = FALSE])
  }
  rows <- rows[!vctrs::vec_in(rows[key_vars], sample[key_vars]), , drop = FALSE]
  rows[
    !duplicated(rows[key_vars]),
    intersect(names(sample), names(rows)),
    drop = FALSE
  ]
}

#' Carry each unit's panel into the recorded rows of its empty parents
#'
#' An export turns those rows into zero rows, which an occasion activates with
#' the panel of their unit.
#' @noRd
panel_empty_parents <- function(records, assigned, key_vars) {
  units <- assigned[
    !duplicated(assigned[key_vars]),
    c(key_vars, ".panel"),
    drop = FALSE
  ]
  lapply(records, function(r) {
    if (is_null(r$rows) || !all(key_vars %in% names(r$rows))) {
      return(r)
    }
    at <- vctrs::vec_match(r$rows[key_vars], units[key_vars])
    r$rows$.panel <- units$.panel[at]
    r
  })
}

#' Refuse an assignment whose units the sample can no longer tell apart
#'
#' A missing draw index would silently coarsen the identity.
#' @noRd
abort_panel_missing_identity <- function(
  stage_num,
  columns,
  occurrence,
  call = caller_env()
) {
  abort_samplyr(
    c(
      "Panel assignment needs {cli::qty(length(columns))}{?a column/columns}
       this sample does not carry.",
      "x" = if (occurrence) {
        "Stage {stage_num} selects with replacement, so its units are draw
         occurrences, and {.field {columns}} is missing."
      } else {
        "Stage {stage_num} builds its assignment units and pools from
         {.field {columns}}."
      },
      "i" = if (occurrence) {
        "Without the draw index, two selections of one cluster read as one
         unit and would take one panel between them."
      },
      "i" = "Design columns are removed by modifying a sample after it was
             executed. Assign panels on the sample {.fn execute} returned."
    ),
    class = "samplyr_error_panel_missing_identity",
    call = call
  )
}

#' Say what a panel count does with certainty units
#'
#' A count declares no occasions, so it reads as rotation groups or as a
#' one-visit split alike. Only certainty units tell the two apart, and
#' subrounds() is what the second needs. A schedule states rotation, so it is
#' not reported.
#' @noRd
inform_panel_certainty <- function(pools, k, stage) {
  certain <- Filter(function(pool) identical(pool$class, "certainty"), pools)
  if (length(certain) == 0L) {
    return(invisible(NULL))
  }
  n_certainty <- sum(vapply(
    certain,
    function(pool) length(pool$indices),
    integer(1)
  ))
  n_pools <- length(certain)
  labels <- vapply(certain, format_pool_stratum, character(1))
  stratified <- !all(labels == "(unstratified)")
  cli_inform(
    c(
      "Stage {stage}: {n_certainty} certainty unit{?s} in {n_pools}
       pool{?s} {qty(n_certainty)}{?is/are} kept apart from the rotating
       panels.",
      "i" = "{qty(n_certainty)}{?It/They} will be active at every occasion of a
             rotation schedule.",
      "i" = "Panel sizes in {qty(n_pools)}{?that pool/those pools} can differ
             by two.",
      if (stratified) {
        c("i" = cli_literal(cli::format_inline("Pools: {.val {labels}}.")))
      },
      "i" = "For a one-visit partition such as fieldwork months, use
             {.code panels = subrounds({k})}."
    ),
    class = "samplyr_message_panel_certainty",
    stage = stage,
    operation = "panel_certainty",
    payload = list(
      pool_keys = if (stratified) labels else character(0),
      n_certainty = n_certainty,
      n_pools = n_pools
    )
  )
}

#' Assign panel labels by blocked random quota within frozen pools
#'
#' @return The sample with a `.panel` column, and the record for the receipt.
#' @noRd
assign_panels <- function(result, spec, context, call = caller_env()) {
  k <- spec$k
  block <- spec$block_size
  key_vars <- context$key_vars

  if (!context$clustered) {
    unit_rows <- seq_len(nrow(result))
    rows_of_unit <- NULL
  } else {
    row_keys <- make_group_key(result, key_vars)
    unit_rows <- which(!duplicated(row_keys))
    rows_of_unit <- match(row_keys, row_keys[unit_rows])
  }

  units <- result[unit_rows, , drop = FALSE]
  pools <- panel_pools(
    units,
    context,
    split_certainty = !is_subrounds_spec(spec)
  )

  # Resolve every pool before consuming RNG state.
  pools <- resolve_small_pools(pools, spec, call = call)
  if (is_null(spec$schedule)) {
    inform_panel_certainty(pools, k, context$stage_num)
  }

  panel <- integer(length(unit_rows))
  pool_records <- vector("list", length(pools))
  for (p in seq_along(pools)) {
    pool <- pools[[p]]
    idx <- panel_pool_order(units, pool$indices, context$control)
    assigned <- assign_blocked_panels(length(idx), k, block, spec$reporting)
    panel[idx] <- assigned$panel
    pool_records[[p]] <- list(
      stratum = pool$stratum,
      class = pool$class,
      activation = pool$activation,
      permanent_reason = pool$permanent_reason,
      size = length(idx),
      keys = make_group_key(units[idx, , drop = FALSE], key_vars),
      blocks = assigned$blocks,
      quotas = block_quotas(assigned$panel, assigned$blocks, k)
    )
  }

  result$.panel <- if (is_null(rows_of_unit)) panel else panel[rows_of_unit]

  record <- list(
    algorithm = "blocked_random_quota",
    # Version 7 indexes the schedule by period and subround. Version 8 writes
    # unit keys as key_value_text() does, independent of scipen.
    version = 8L,
    panels = k,
    assignment_stage = context$stage_num,
    block_size = block,
    r_min = spec$r_min,
    unit = context$unit,
    key_vars = key_vars,
    pool_vars = context$pool_vars,
    control_ordered = length(context$control) > 0L,
    # Permanence is defined at the assignment stage.
    certainty = if (is_subrounds_spec(spec)) "assigned" else "permanent",
    small_pool_policy = spec$small_pool %||% "error",
    schedule = spec$schedule,
    pools = pool_records
  )

  list(sample = result, record = record)
}

#' The assignment record this package knows how to read
#'
#' Quotas belong to this algorithm, so a record naming another is refused.
#' @noRd
panel_record_algorithm <- "blocked_random_quota"

#' The record versions this build knows how to read
#'
#' A set, not a ceiling. A version below any that existed is unreadable too.
#' @noRd
supported_panel_record_versions <- 8L

#' Read an assignment record under the law it names
#'
#' Checks algorithm and version, then normalizes, then validates fields, and
#' the order matters. `NULL` in is `NULL` out.
#' @return The normalized record, which every later reader should use.
#' @noRd
#' @param receipt `TRUE` for the record of a receipt, whose schedule carries
#'   no occasion index, since replay numbers the occasions again.
prepare_panel_record <- function(
  record,
  what,
  receipt = FALSE,
  call = caller_env()
) {
  check_panel_record_supported(record, what, call = call)
  check_panel_record_fields(record, what, call = call)
  check_panel_record_pools(record, what, call = call)
  checked <- check_panel_record_schedule(
    record,
    what,
    receipt = receipt,
    call = call
  )
  if (receipt && !is_null(checked)) {
    # Replay reads the schedule as checked, not the stored rows again.
    record[["schedule"]] <- checked
  }
  if (!is_null(record)) {
    # Coerce assignment stages only after validation.
    record$assignment_stage <- as.integer(record$assignment_stage)
  }
  record
}

#' @param record The assignment record, or `NULL` for a sample drawn whole.
#' @noRd
check_panel_record_supported <- function(record, what, call = caller_env()) {
  if (is_null(record)) {
    return(invisible(NULL))
  }

  if (!is.list(record)) {
    shown <- describe_record_value(record)
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment record is not a record.",
        "x" = "The receipt carries {shown} where the assignment belongs.",
        "i" = "An assignment record is a set of named fields. A bare value
               states neither the algorithm it was made under nor the version
               that fixes what its fields mean."
      ),
      class = "samplyr_error_panel_record_malformed",
      call = call
    )
  }

  algorithm <- record$algorithm
  if (!identical(algorithm, panel_record_algorithm)) {
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment was not made by an algorithm it can read.",
        "x" = "The record names {.val {algorithm %||% NA_character_}}, and
               {.val {panel_record_algorithm}} is what this version knows.",
        "i" = "The quotas of one algorithm are not the quotas of another, so
               reading them across would state a probability law the sample
               was not drawn under."
      ),
      class = "samplyr_error_panel_record_unsupported",
      call = call
    )
  }

  version <- record$version
  stated <- length(version) == 1L && is_integerish_numeric(version)
  if (stated && version %in% supported_panel_record_versions) {
    return(invisible(NULL))
  }

  if (
    stated && version >= 1 && version < min(supported_panel_record_versions)
  ) {
    reason <- if (version == 7) {
      "The record is version 7, which writes the keys of its units by an
       earlier rule, so they may name none of this sample's units. This build
       reads version {supported_panel_record_versions}."
    } else {
      "The record is version {version}, which indexes its schedule by
       occasion. This build reads version {supported_panel_record_versions},
       indexed by period and subround."
    }
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment record is older than this version of samplyr reads.",
        "x" = reason,
        "i" = "Execute the design again to write a current record."
      ),
      class = "samplyr_error_panel_record_unsupported",
      call = call
    )
  }

  if (stated && version > max(supported_panel_record_versions)) {
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment record is newer than this version of samplyr.",
        "x" = "The record is version {version}. This build reads
               {supported_panel_record_versions}.",
        "i" = "Install a samplyr new enough to have written it."
      ),
      class = "samplyr_error_panel_record_unsupported",
      call = call
    )
  }

  shown <- if (length(version) == 0L) {
    "no version"
  } else {
    describe_record_value(version)
  }
  abort_samplyr(
    c(
      "{what} is computed from the panel assignment, and this sample's
       assignment record does not state a version this build can read.",
      "x" = "The record states {shown}. This build reads
             {supported_panel_record_versions}.",
      "i" = "The version fixes which probability law a block's quotas encode,
             so an unrecognized one cannot be read as the current one."
    ),
    class = "samplyr_error_panel_record_unsupported",
    call = call
  )
}

#' The record a receipt states, without any pools it carries
#'
#' Replay draws the pools again from the design, the frames and the seed, and
#' never reads pools a receipt lists, so they are not judged either.
#' @noRd
receipt_panel_record <- function(record) {
  if (is.list(record) && !is.data.frame(record)) {
    record$pools <- NULL
  }
  record
}

#' Read a receipt's assignment record, without its pools
#' @noRd
prepare_receipt_record <- function(record, what, call = caller_env()) {
  prepare_panel_record(
    receipt_panel_record(record),
    what,
    receipt = TRUE,
    call = call
  )
}

#' The schedule of a saved record, as the assignment wrote it
#'
#' Activation reads the schedule by panel and occasion, so a value outside
#' the record's panels, a missing activation flag or a grid with rows left
#' out would fail inside base R or read the wrong panels. Each value is
#' checked as stored before any is converted. The schedule is then rebuilt by
#' the rules `execute()` applies to a `panels` schedule and must come out as
#' stored: the complete grid of the record's panels by its occasions, with
#' the `r_min` and block size the record states. A receipt's schedule is read
#' the same way, without the occasion index, and must give the checksum the
#' receipt records. A receipt that records a checksum carries its schedule.
#' @return For a receipt, the schedule as a typed table, which replay reads
#'   in place of the stored rows. For a saved sample, the schedule unchanged.
#'   `NULL` without a schedule.
#' @noRd
check_panel_record_schedule <- function(
  record,
  what,
  receipt = FALSE,
  call = caller_env()
) {
  # Exact names, since `$` would read `schedule_checksum` for `schedule`.
  schedule <- record[["schedule"]]
  checksum <- record[["schedule_checksum"]]
  refuse <- function(requirement, stated) {
    abort_panel_record_malformed(requirement, stated, what = what, call = call)
  }
  # A saved sample states no schedule as NULL, a JSON receipt also as an
  # empty array or object.
  if (
    is_null(schedule) ||
      (receipt &&
        is.list(schedule) &&
        !is.data.frame(schedule) &&
        length(schedule) == 0L)
  ) {
    if (receipt && length(checksum) > 0L) {
      refuse(
        "must carry the schedule its {.field schedule_checksum} was computed
         from",
        checksum
      )
    }
    return(invisible(NULL))
  }
  # Every reader of a record checks it, so a schedule found valid is kept.
  seen <- rlang::hash(list(
    schedule,
    record[["panels"]],
    record[["r_min"]],
    record[["block_size"]],
    checksum,
    receipt
  ))
  kept <- checked_schedules[[seen]]
  if (!is_null(kept)) {
    return(kept)
  }
  fields <- c(
    if (!receipt) "occasion",
    "panel",
    "period",
    "subround",
    "active",
    "visit"
  )
  # A JSON schedule is a list of rows, a saved one a table of columns.
  if (
    is.data.frame(schedule) &&
      all(vapply(
        schedule,
        function(col) {
          is.atomic(col) && !is.factor(col)
        },
        logical(1)
      ))
  ) {
    n <- nrow(schedule)
    has <- function(name) name %in% names(schedule)
    cells <- function(name) as.list(schedule[[name]])
  } else if (
    receipt &&
      !is.data.frame(schedule) &&
      is.list(schedule) &&
      all(vapply(
        schedule,
        function(row) {
          is.list(row) && !is.data.frame(row)
        },
        logical(1)
      ))
  ) {
    n <- length(schedule)
    has <- function(name) {
      all(vapply(schedule, function(row) name %in% names(row), logical(1)))
    }
    cells <- function(name) lapply(schedule, function(row) row[[name]])
  } else {
    refuse("must carry its schedule as a table of rows", schedule)
  }
  missing <- Filter(Negate(has), fields)
  if (length(missing) > 0L) {
    refuse(
      paste0(
        "must carry the {.field ",
        missing[[1L]],
        "} field on every ",
        "row of its schedule"
      ),
      if (is.data.frame(schedule)) names(schedule) else n
    )
  }
  k <- record[["panels"]]
  if (!(length(k) == 1L && is_integerish_numeric(k) && k >= 1)) {
    refuse("must state its {.field panels} count", k)
  }
  # One whole number of 1 or more per row, checked before it is converted,
  # so "1" or 1.5 is refused rather than coerced.
  numbered <- function(
    name,
    top = .Machine$integer.max,
    nullable = FALSE,
    requirement
  ) {
    values <- cells(name)
    blank <- function(v) {
      is_null(v) || (length(v) == 1L && is.atomic(v) && is.na(v))
    }
    ok <- vapply(
      values,
      function(v) {
        (nullable && blank(v)) ||
          (length(v) == 1L &&
            is.numeric(v) &&
            !is.na(v) &&
            is.finite(v) &&
            v >= 1 &&
            v <= top &&
            v == trunc(v))
      },
      logical(1)
    )
    bad <- which(!ok)[1L]
    if (!is.na(bad)) {
      refuse(paste0(requirement, ", and row ", bad, " does not"), values[[bad]])
    }
    vapply(
      values,
      function(v) {
        if (blank(v)) NA_integer_ else as.integer(v)
      },
      integer(1)
    )
  }
  index <- list()
  for (name in c(if (!receipt) "occasion", "period", "subround")) {
    index[[name]] <- numbered(
      name,
      requirement = paste0(
        "must number the {.field ",
        name,
        "} of each ",
        "schedule row from 1"
      )
    )
  }
  panel <- numbered(
    "panel",
    top = k,
    requirement = paste0(
      "must number the {.field panel} of each schedule ",
      "row from 1 to ",
      k
    )
  )
  flags <- cells("active")
  ok <- vapply(
    flags,
    function(v) {
      length(v) == 1L && is.logical(v) && !is.na(v)
    },
    logical(1)
  )
  bad <- which(!ok)[1L]
  if (!is.na(bad)) {
    refuse(
      paste0(
        "must state whether each schedule row is {.field active}, and ",
        "row ",
        bad,
        " (panel ",
        panel[bad],
        ", period ",
        index$period[bad],
        ") does not"
      ),
      flags[[bad]]
    )
  }
  active <- vapply(flags, isTRUE, logical(1))
  visit <- numbered(
    "visit",
    nullable = TRUE,
    requirement = "must number the {.field visit} of each active schedule row
                   from 1"
  )

  # The grid the writer builds from these rows.
  given <- data.frame(
    panel = panel,
    period = index$period,
    subround = index$subround,
    active = active,
    visit = visit
  )
  rebuilt <- tryCatch(
    normalize_panel_schedule(given, min_panels = 1L, call = call),
    samplyr_error = function(cnd) cnd
  )
  if (inherits(rebuilt, "samplyr_error")) {
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment record carries a schedule no assignment writes.",
        "x" = "{cli::ansi_strip(conditionMessage(rebuilt))}",
        "i" = "Execute the design again to write a current record."
      ),
      class = "samplyr_error_panel_record_malformed",
      call = call
    )
  }
  grid <- rebuilt$schedule
  stored <- given
  if (!receipt) {
    stored$occasion <- index$occasion
  }
  by_occasion <- function(df) {
    df <- df[
      order(df$period, df$subround, df$panel),
      names(stored),
      drop = FALSE
    ]
    rownames(df) <- NULL
    df
  }
  if (
    rebuilt$k != k ||
      nrow(grid) != nrow(stored) ||
      !identical(by_occasion(grid), by_occasion(stored))
  ) {
    refuse(
      paste0(
        "must carry the complete grid of its ",
        k,
        " panels by its ",
        "occasions, each occasion numbered in order of period and ",
        "subround"
      ),
      paste(nrow(stored), "rows")
    )
  }
  # The assignment's block size follows from the schedule, so a schedule cut
  # to fewer occasions that changes it would replay another assignment.
  same <- function(stated, rebuilt) {
    length(stated) == 1L &&
      is.numeric(stated) &&
      !is.na(stated) &&
      stated == rebuilt
  }
  if (
    !same(record[["r_min"]], rebuilt$r_min) ||
      !same(record[["block_size"]], rebuilt$block_size)
  ) {
    refuse(
      paste0(
        "must state the {.field r_min} and {.field block_size} its ",
        "schedule gives, ",
        rebuilt$r_min,
        " and ",
        rebuilt$block_size
      ),
      c(record[["r_min"]], record[["block_size"]])
    )
  }
  if (receipt) {
    stated <- checksum
    if (
      !(length(stated) == 1L &&
        is.character(stated) &&
        grepl("^[0-9a-f]{32}$", stated))
    ) {
      refuse(
        "must state the {.field schedule_checksum} of its schedule",
        stated
      )
    }
    if (!identical(stated, schedule_checksum(given))) {
      abort_samplyr(
        c(
          "{what} is computed from the panel assignment, and this design
           file's schedule is not the one its execution recorded.",
          "x" = "The schedule's MD5 checksum does not match its
                 {.field schedule_checksum}, so a row was changed, added or
                 removed after the file was written.",
          "i" = "Replay the file as written, or execute the design again
                 with the schedule wanted."
        ),
        class = "samplyr_error_panel_record_malformed",
        call = call
      )
    }
  }
  if (length(ls(checked_schedules)) >= 64L) {
    rm(list = ls(checked_schedules), envir = checked_schedules)
  }
  checked <- if (receipt) given else schedule
  checked_schedules[[seen]] <- checked
  checked
}

#' The MD5 checksum a design file records of its schedule
#'
#' Computed from one line per row, `panel,period,subround,active,visit`, in
#' order of period, subround and panel, with `active` written `true` or
#' `false`, `visit` empty where it is missing, and lines ending in a line
#' feed. Any language can compute it from the rows the file lists. It detects
#' a schedule edited after the execution it records, not one edited with its
#' checksum.
#' @param schedule A table with the five columns.
#' @noRd
schedule_checksum <- function(schedule) {
  rows <- order(schedule$period, schedule$subround, schedule$panel)
  visit <- as.integer(schedule$visit[rows])
  lines <- paste(
    as.integer(schedule$panel[rows]),
    as.integer(schedule$period[rows]),
    as.integer(schedule$subround[rows]),
    ifelse(as.logical(schedule$active[rows]), "true", "false"),
    ifelse(is.na(visit), "", as.character(visit)),
    sep = ","
  )
  path <- tempfile()
  on.exit(unlink(path))
  writeBin(charToRaw(paste0(lines, "\n", collapse = "")), path)
  unname(tools::md5sum(path))
}

#' The schedules `check_panel_record_schedule()` found valid, by hash, with
#' the table it returned for each
#' @noRd
checked_schedules <- new.env(parent = emptyenv())

#' The pools of a saved sample's record, as the assignment wrote them
#'
#' Readers index blocks and quotas by position, so a pool laid out another way
#' would be read as a different probability law, or fail inside base R. A
#' receipt carries no pools, and a record without them is left to the
#' coverage check of its reader.
#' @noRd
check_panel_record_pools <- function(record, what, call = caller_env()) {
  pools <- record$pools
  if (is_null(pools)) {
    return(invisible(NULL))
  }
  refuse <- function(problem, env = caller_env()) {
    abort_samplyr(
      c(
        "{what} is computed from the panel assignment, and this sample's
         assignment record lists its pools in a form no assignment writes.",
        "x" = problem,
        "i" = "Execute the design again to write a current record."
      ),
      class = "samplyr_error_panel_record_malformed",
      call = call,
      envir = env
    )
  }
  if (!is.list(pools) || is.data.frame(pools)) {
    refuse("The pools are not a list of pools.")
  }
  k <- record$panels
  if (!(length(k) == 1L && is_integerish_numeric(k) && k >= 1)) {
    refuse("The record states no panel count for its quotas.")
  }
  for (p in seq_along(pools)) {
    pool <- pools[[p]]
    if (!is.list(pool) || is.data.frame(pool)) {
      refuse("Pool {p} is not a set of named fields.")
    }
    keys <- pool$keys
    if (!is.character(keys) || anyNA(keys)) {
      refuse("Pool {p} does not name its units by their key text.")
    }
    if (anyDuplicated(keys) > 0L) {
      repeated <- sum(duplicated(keys))
      refuse("Pool {p} lists {repeated} unit{?s} twice.")
    }
    if (
      !(length(pool$activation) == 1L &&
        pool$activation %in% c("rotating", "permanent"))
    ) {
      shown <- describe_record_value(pool$activation)
      refuse(
        "Pool {p} states activation {shown}, not {.val rotating} or
              {.val permanent}."
      )
    }
    blocks <- pool$blocks
    if (
      length(blocks) > 0L &&
        !(is_integerish_numeric(blocks) && all(blocks >= 1))
    ) {
      refuse("Pool {p} has block sizes that are not positive whole numbers.")
    }
    size <- pool$size
    if (
      !(length(size) == 1L &&
        is_integerish_numeric(size) &&
        size == length(keys) &&
        size == sum(blocks))
    ) {
      shown <- describe_record_value(size)
      refuse(
        "Pool {p} states a size of {shown}, lists {length(keys)}
              key{?s} and has blocks of {sum(blocks)} unit{?s}."
      )
    }
    quotas <- pool$quotas
    if (
      !(is.matrix(quotas) &&
        is.numeric(quotas) &&
        nrow(quotas) == length(blocks) &&
        ncol(quotas) == k)
    ) {
      refuse(
        "Pool {p} has no quota matrix of {length(blocks)} block{?s} by
              {k} panel{?s}."
      )
    }
    if (anyNA(quotas) || any(quotas < 0) || any(quotas != round(quotas))) {
      refuse("Pool {p} has quotas that are not counts.")
    }
    if (any(rowSums(quotas) != blocks)) {
      refuse("The quotas of pool {p} do not add up to its block sizes.")
    }
  }
  flat <- unlist(lapply(pools, function(pool) pool$keys), use.names = FALSE)
  if (anyDuplicated(flat) > 0L) {
    shared <- length(unique(flat[duplicated(flat)]))
    refuse("{shared} unit{?s} {?is/are} listed in more than one pool.")
  }
  invisible(NULL)
}

#' What a record has to carry to be one
#'
#' A record missing its stage, unit or identity columns is refused, not
#' filled in. Of these fields only `assignment_stage` can come from a design
#' file. Pools are not checked.
#' @noRd
check_panel_record_fields <- function(record, what, call = caller_env()) {
  if (is_null(record)) {
    return(invisible(NULL))
  }

  if (
    !(length(record$certainty) == 1L &&
      record$certainty %in% c("permanent", "assigned"))
  ) {
    abort_panel_record_malformed(
      "must state {.field certainty} as {.val permanent} or {.val assigned}",
      record$certainty,
      what = what,
      call = call
    )
  }

  stage <- record$assignment_stage
  if (!(length(stage) == 1L && is_integerish_numeric(stage) && stage >= 1)) {
    abort_panel_record_malformed(
      "must state {.field assignment_stage} as one whole stage number of 1 or
       more",
      stage,
      what = what,
      call = call
    )
  }

  unit <- record$unit
  if (!(length(unit) == 1L && is.character(unit) && unit %in% panel_units)) {
    abort_panel_record_malformed(
      "must name {.field unit} as one of {.val {panel_units}}",
      unit,
      what = what,
      call = call
    )
  }

  if (!valid_record_columns(record$key_vars, allow_none = FALSE)) {
    abort_panel_record_malformed(
      "must list {.field key_vars} as one or more distinct column names",
      record$key_vars,
      what = what,
      call = call
    )
  }

  # Empty pool variables mean one pool while empty key variables name nothing.
  if (!valid_record_columns(record$pool_vars, allow_none = TRUE)) {
    abort_panel_record_malformed(
      "must list {.field pool_vars} as distinct column names, or none at all
       for a single pool",
      record$pool_vars,
      what = what,
      call = call
    )
  }

  policy <- record$small_pool_policy
  if (
    !(length(policy) == 1L &&
      is.character(policy) &&
      policy %in% c("error", "permanent"))
  ) {
    abort_panel_record_malformed(
      "must state {.field small_pool_policy} as {.val error} or
       {.val permanent}",
      policy,
      what = what,
      call = call
    )
  }
  schedule <- record[["schedule"]]
  # Only a schedule declared at the master draw can make a pool permanent.
  if (
    identical(policy, "permanent") &&
      (identical(record$certainty, "assigned") || length(schedule) == 0L)
  ) {
    abort_panel_record_malformed(
      "must state {.field small_pool_policy} as {.val error} unless the
       master declared a schedule of its own",
      policy,
      what = what,
      call = call
    )
  }

  invisible(NULL)
}

#' The units an assignment record names
#' @noRd
panel_units <- c("cluster", "occurrence", "element")

#' A list of column names, as a record may state one
#'
#' A character vector, or a list of strings as read from JSON. Every name
#' must be non-missing, non-empty and distinct.
#' @noRd
valid_record_columns <- function(x, allow_none) {
  if (is.list(x)) {
    each_a_name <- vapply(
      x,
      function(v) is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v),
      logical(1),
      USE.NAMES = FALSE
    )
    if (!all(each_a_name)) {
      return(FALSE)
    }
    x <- as.character(unlist(x, use.names = FALSE))
  }
  is.character(x) &&
    (allow_none || length(x) > 0L) &&
    !anyNA(x) &&
    all(nzchar(x)) &&
    anyDuplicated(x) == 0L
}

#' @param requirement A cli clause completing "A version-3 panel assignment".
#' @param stated The value the record carries.
#' @noRd
abort_panel_record_malformed <- function(
  requirement,
  stated,
  what,
  call = caller_env()
) {
  shown <- describe_record_value(stated)
  abort_samplyr(
    c(
      "{what} is computed from the panel assignment, and this sample's
       assignment record does not carry the version it states.",
      "x" = paste0(
        "A version-{supported_panel_record_versions} panel
             assignment ",
        requirement,
        ". This record states {shown}."
      ),
      "i" = "The version fixes which fields the record carries and what they
             mean, so a record numbered {supported_panel_record_versions} is
             read as that version rather than repaired into it."
    ),
    class = "samplyr_error_panel_record_malformed",
    call = call
  )
}

#' A record field's value, as plain text for a diagnostic
#'
#' Plain text, since cli markup in an interpolated value prints as itself.
#' @noRd
describe_record_value <- function(value) {
  # Flatten a JSON list of strings to a character vector.
  if (
    is.list(value) &&
      all(vapply(
        value,
        function(v) is.character(v) && length(v) == 1L,
        logical(1),
        USE.NAMES = FALSE
      ))
  ) {
    value <- as.character(unlist(value, use.names = FALSE))
  }
  if (is_null(value) || length(value) == 0L) {
    return("nothing")
  }
  if (is.character(value)) {
    return(toString(ifelse(
      is.na(value),
      "a missing value",
      encodeString(value, quote = "\"")
    )))
  }
  if (length(value) > 1L) {
    return(paste0(length(value), " values of type ", typeof(value)))
  }
  if (is.atomic(value) && is.na(value)) {
    return("a missing value")
  }
  if (is.numeric(value)) {
    return(format(value))
  }
  paste0("a ", typeof(value), " value")
}

#' Resolve every pool's activation before any assignment is drawn
#'
#' A rotating pool of at most `k - r_min` units is short, or with reporting
#' periods, of at most the groups the leanest period leaves inactive. A
#' promoted pool is not selection-certain, so readers branch on
#' `activation`, not `class`.
#' @noRd
resolve_small_pools <- function(pools, spec, call = caller_env()) {
  policy <- spec$small_pool %||% "error"
  reporting <- spec$reporting
  threshold <- reporting$threshold %||% (spec$k - spec$r_min)

  pools <- lapply(pools, function(pool) {
    if (identical(pool$class, "certainty")) {
      pool$activation <- "permanent"
      pool$permanent_reason <- "selection_certainty"
    } else {
      pool$activation <- "rotating"
      pool$permanent_reason <- NA_character_
    }
    pool
  })

  certain <- vapply(
    pools,
    function(pool) identical(pool$activation, "permanent"),
    logical(1)
  )
  if (isTRUE(spec$from_plan) && any(certain)) {
    abort_samplyr(
      c(
        "An {.cls svyplan_schedule} cannot assign selection-certainty units
         to its rotating panels.",
        "i" = "Execute this design with an explicit panel schedule until
               certainty-aware overlap planning is supported."
      ),
      class = "samplyr_error_plan_certainty",
      call = call
    )
  }

  # No schedule means no occasion can be short.
  if (is_null(spec$schedule)) {
    return(pools)
  }

  short <- vapply(
    pools,
    function(pool) {
      identical(pool$activation, "rotating") &&
        length(pool$indices) <= threshold
    },
    logical(1)
  )
  if (!any(short)) {
    return(pools)
  }

  n_short <- sum(short)
  sizes <- vapply(pools[short], function(pool) length(pool$indices), integer(1))
  labels <- paste0(
    vapply(pools[short], format_pool_stratum, character(1)),
    " (",
    sizes,
    ")"
  )

  if (identical(policy, "error") && is_subrounds_spec(spec)) {
    abort_samplyr(
      c(
        "Every subround needs units from every pool.",
        "x" = "{qty(n_short)}{n_short} pool{?s} hold{?s/} fewer units than
               the {spec$k} subrounds, so some subround would hold none of
               {qty(n_short)}{?its/their} units: {.val {labels}}.",
        "i" = "Give each stratum at least {spec$k} units, ideally a multiple
               of {spec$k} so every subround gets the same number, or use
               fewer subrounds."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }
  if (identical(policy, "error") && !is_null(reporting)) {
    abort_samplyr(
      c(
        "A rotation schedule must leave every pool a unit to activate in
         each reporting period.",
        "x" = "{qty(n_short)}{n_short} pool{?s} hold{?s/} at most
               {threshold} unit{?s} against {reporting$groups} rotation
               groups, of which the leanest period activates
               {reporting$groups - threshold}, so some period would select
               none of {qty(n_short)}{?its/their} units: {.val {labels}}.",
        "i" = "Use fewer rotation groups, activate more groups per period,
               take more units per pool, or set
               {.code small_pool = \"permanent\"} to activate
               {qty(n_short)}{?this pool/these pools} at every occasion."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }
  if (identical(policy, "error")) {
    abort_samplyr(
      c(
        "A rotation schedule must leave every pool a unit to activate.",
        "x" = "{qty(n_short)}{n_short} pool{?s} hold{?s/} at most
               {threshold} unit{?s} against {spec$k} panels and
               {.field r_min} = {spec$r_min}, so some occasion would select none
               of {qty(n_short)}{?it/them}: {.val {labels}}.",
        "i" = "Use fewer panels, activate more panels per occasion, take more
               units per pool, or set {.code small_pool = \"permanent\"} to
               activate {qty(n_short)}{?this pool/these pools} at every
               occasion."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }

  for (p in which(short)) {
    pools[[p]]$activation <- "permanent"
    pools[[p]]$permanent_reason <- "small_pool"
  }
  cli_warn(
    c(
      "!" = "{qty(n_short)}{n_short} pool{?s} {?is/are} too small to rotate
             and {?is/are} now active at every occasion: {.val {labels}}.",
      "i" = "{qty(n_short)}{?Its/Their} units are permanent rather than
             rotating, so occasion sizes, overlap and repeated interviewing all
             increase."
    ),
    class = "samplyr_warning_panel_small_pool",
    call = call
  )
  pools
}

#' A pool's stratum, as a short label
#'
#' `empty` is the label of an unstratified pool.
#' @noRd
format_pool_stratum <- function(pool, empty = "(unstratified)") {
  if (is_null(pool$stratum) || length(pool$stratum) == 0L) {
    return(empty)
  }
  paste0(
    names(pool$stratum),
    " = ",
    vapply(pool$stratum, function(v) format(v)[1], character(1)),
    collapse = ", "
  )
}

#' The units an occasion takes from each block of a pool
#'
#' Fails with "incorrect number of dimensions" when `quotas` came back from
#' JSON as a list rather than a matrix.
#' @noRd
pool_take <- function(pool, panels) {
  as.integer(rowSums(pool$quotas[, panels, drop = FALSE]))
}

#' Split assignment units into frozen pools
#'
#' Strata within the realized ancestor occurrence, each split into rotating
#' and certainty parts unless the assignment is periods, which keeps
#' certainty units with the others. Pool order is deterministic for seed
#' reproducibility.
#' @noRd
panel_pools <- function(units, context, split_certainty = TRUE) {
  if (length(context$pool_vars) == 0L) {
    indices <- list(seq_len(nrow(units)))
    key_df <- NULL
  } else {
    groups <- split_row_indices(units, context$pool_vars)
    indices <- groups$indices
    key_df <- groups$key_df
  }

  certainty <- if (split_certainty) {
    panel_certainty_flag(units, context$certainty_col)
  } else {
    rep(FALSE, nrow(units))
  }

  pools <- list()
  for (g in seq_along(indices)) {
    idx <- indices[[g]]
    stratum <- if (is_null(key_df)) {
      NULL
    } else {
      as.list(key_df[g, , drop = FALSE])
    }
    parts <- list(
      rotating = idx[!certainty[idx]],
      certainty = idx[certainty[idx]]
    )
    for (class in names(parts)) {
      if (length(parts[[class]]) > 0L) {
        pools[[length(pools) + 1L]] <- list(
          stratum = stratum,
          class = class,
          indices = parts[[class]]
        )
      }
    }
  }
  pools
}

#' Selection certainty at the assignment stage, and only there
#'
#' A certain ancestor says nothing about whether this stage's units rotate.
#' @noRd
panel_certainty_flag <- function(units, certainty_col) {
  if (!certainty_col %in% names(units)) {
    return(rep(FALSE, nrow(units)))
  }
  flag <- as.logical(units[[certainty_col]])
  !is.na(flag) & flag
}

#' Order the units of one pool before blocking
#'
#' Control order if declared, else realized order. The sort is stable.
#' @noRd
panel_pool_order <- function(units, idx, control_quos) {
  if (length(control_quos) == 0L || length(idx) <= 1L) {
    return(idx)
  }
  idx[control_order(units[idx, , drop = FALSE], control_quos)]
}

#' Blocked random quota labels for one pool
#'
#' @param m Pool size in assignment units.
#' @param k Number of panels.
#' @param block Block size, from `panel_block_size()`.
#' @param reporting Rotation groups from `schedule_period_groups()`, or
#'   `NULL`. With groups, a partial block covers the groups before their
#'   subrounds.
#' @return `panel`, the labels in pool order, and `blocks`, their sizes.
#' @noRd
assign_blocked_panels <- function(
  m,
  k,
  block = panel_block_size(k, 1L),
  reporting = NULL
) {
  if (m == 0L) {
    return(list(panel = integer(0), blocks = integer(0)))
  }

  # Permute panel labels while keeping deterministic quotas.
  labels <- sample.int(k)
  if (!is_null(reporting)) {
    labels <- spread_panel_order(
      labels,
      reporting$group,
      reporting$subround
    )
  }
  labels <- labels[rep_len(seq_len(k), m)]
  sizes <- panel_block_sizes(m, block)

  panel <- integer(m)
  start <- 0L
  for (size in sizes) {
    at <- start + seq_len(size)
    # Avoid bare `sample()` on length-one pools.
    panel[at] <- labels[at][sample.int(size)]
    start <- start + size
  }
  list(panel = panel, blocks = sizes)
}

#' Reorder a random permutation of panels to cover groups first
#'
#' Each next label comes from the group used least so far, then from the
#' subround used least, and the permutation breaks the remaining ties. The
#' first `g` labels then hold `g` distinct groups, spread over subrounds.
#' @param perm A random permutation of the panels.
#' @noRd
spread_panel_order <- function(perm, group, subround) {
  k <- length(perm)
  rank <- match(seq_len(k), perm)
  group_used <- integer(max(group))
  sub_used <- integer(max(subround))
  left <- rep(TRUE, k)
  out <- integer(k)
  for (i in seq_len(k)) {
    cand <- which(left)
    pick <- cand[order(
      group_used[group[cand]],
      sub_used[subround[cand]],
      rank[cand]
    )[1L]]
    out[i] <- pick
    left[pick] <- FALSE
    group_used[group[pick]] <- group_used[group[pick]] + 1L
    sub_used[subround[pick]] <- sub_used[subround[pick]] + 1L
  }
  out
}

#' Sizes of the consecutive blocks of one pool
#'
#' A pool under one block is one block. A remainder spreads over full blocks.
#' @noRd
panel_block_sizes <- function(m, block) {
  m <- as.integer(m)
  block <- as.integer(block)
  if (m < block) {
    return(m)
  }
  n_full <- m %/% block
  tail <- m %% block
  base <- tail %/% n_full
  extra <- tail %% n_full
  rep(block + base, n_full) + c(rep(1L, extra), rep(0L, n_full - extra))
}

#' Realized panel quotas of each block
#' @noRd
block_quotas <- function(panel, sizes, k) {
  quotas <- matrix(0L, nrow = length(sizes), ncol = k)
  start <- 0L
  for (b in seq_along(sizes)) {
    quotas[b, ] <- tabulate(panel[start + seq_len(sizes[b])], k)
    start <- start + sizes[b]
  }
  quotas
}
