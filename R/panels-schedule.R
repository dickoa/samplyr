## Shared schedule validation

# Master and program schedules share the same table checks.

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
#' Panels with the same visits in every period form a group, since in the
#' schedule they differ only by their subround. A pool has a unit in every
#' period once it contains more units than the number of groups inactive in
#' the period with the fewest active groups.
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
        "{.field visit} must contain whole numbers of 1 or more, or {.val NA}.",
        "i" = "It numbers the interviews of a panel within a cohort, and a
               cohort opens where it is 1."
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
                 later stages of the panel are drawn again."
        ),
        class = "samplyr_error_schedule_visit",
        call = call
      )
    }
  }
  visit
}

#' Stop with an error for a cohort column that does not match the visits
#'
#' The cohort is read from `visit`, so a `cohort` column only restates it.
#' Within a panel it must change exactly where a visit of 1 opens a new
#' cohort. Inactive rows have no cohort and are not read.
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

#' Check that a schedule is a data frame with `panel` and `period` columns,
#' before any other column is read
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
        "A schedule gives time in {.field period} and an optional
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
        "{subject$upper} requires a {.field panel} and a {.field period}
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
#' which argument contains the schedule.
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
      "The {.field {name}} column of a {.arg {arg}} schedule must contain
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
               {.field subround}, and has a {.field wave} column, so it can
               contain several waves per period.",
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

#' Occasions as a message reads them: `2`, `1 and 2`, `1 to 3`, or `1, 3 and 5`
#' @noRd
occasion_span <- function(occasions) {
  occasions <- sort(as.integer(occasions))
  n <- length(occasions)
  if (n == 1L) {
    return(as.character(occasions))
  }
  if (n > 2L && all(diff(occasions) == 1L)) {
    return(paste(occasions[1L], "to", occasions[n]))
  }
  paste(paste(occasions[-n], collapse = ", "), "and", occasions[n])
}

#' Block size for a pool
#'
#' Large enough that the `r_min` panels of the occasion with the fewest
#' active panels have two active units per block, the smallest number with a
#' within-block variance estimate.
#' @noRd
panel_block_size <- function(k, r_min) {
  as.integer(k * ceiling(2 / r_min))
}
