## Rotation programs

#' Link the selections of a replenishing rotating panel
#'
#' @description
#' A rotating panel that replenishes is drawn as a series of executions: a
#' start-up master from the first version of the frame, then one
#' refreshment selection from each later version. `rotation_program()`
#' records the samples of the program, the period at which each enters, and
#' the components active at each occasion, so that [execute()] can return an
#' occasion across all of them.
#'
#' @details
#' # Selections
#'
#' `selections` is a named list of executed samples, one per selection of
#' units from a frame. A selection is either divided into panels, drawn with
#' `panels`, or drawn whole, without `panels`. A selection drawn whole has
#' one panel, numbered 1, that contains all its rows. Its activation is not
#' a subsample, so its weights are unchanged. A selection divided into
#' [subrounds()] cannot be registered, because a subround is visited once.
#'
#' A master whose panels open several cohorts, drawn with a schedule that
#' has a `visit` column (see [panel_assignment]), is never complete and is
#' registered as it is. Its occasion uses the cohorts drawn up to that
#' occasion, as `execute(master, period = p)` does, and [execute()] stops
#' with an error at an occasion whose cohort is not drawn yet. Such a master
#' enters at period 1, and the schedule of the program must activate its
#' panels at the occasions where the schedule of the master does. The
#' program keeps the master as it was registered, so register the program
#' again after each cohort is drawn. An occasion of such a master has no
#' receipt, and the master is written instead.
#'
#' # Entry periods and schedule
#'
#' With a data-frame schedule, `entry_period` gives the period at which each
#' selection enters the program. It is declared, not inferred from the first
#' active occasion, because a selection can be drawn early and held in
#' reserve. No selection is active before it enters.
#'
#' `schedule` is a data frame with `selection`, a name from `selections`,
#' an integer `panel`, an integer `period`, an optional integer `subround`
#' and an optional logical `active`, read as a schedule of `panels` (see
#' [panel_assignment]). A combination that is absent is inactive. For a
#' program of one selection, the `selection` column can be omitted. Activity
#' can stop and start again, as in a 4-8-4 rotation (Smith, Lynn and Elliot
#' 2009, section 2.4.1). Every selection must be active at some occasion,
#' every occasion must have an active selection, and the schedule must
#' activate at least as many panels of a selection as the blocks of its
#' assignment were built for.
#'
#' # Planning schedules
#'
#' With an `svyplan_schedule`, the entry periods come from the plan, and
#' `entry_period` must be omitted. The program is registered through
#' `through`, and the selections of `plan$selections` that enter by then are
#' supplied under the names of the plan (`startup`, `period_2`, ...).
#' `rotation_program()` checks the panel counts and the number of units
#' selected against the plan. The occasions of the program are the periods
#' and subrounds of the plan, so a plan with `horizon = 8` and
#' `subrounds = 3` has 24. `through = 2` registers through the last
#' subround of period 2, and `through = c(period = 2, subround = 1)` through
#' its first. Each selection is drawn with the number of panels given in
#' `plan$selections$panels`. With `subrounds = 3`, a selection after the
#' start-up has one panel per subround and is drawn with `panels = 3`.
#'
#' # Occasions
#'
#' `execute(program, period = p, subround = s)` returns one occasion, a
#' `rotation_occasion`, which is a list with one sample per active
#' selection. Each sample has its own receipt and the exact activation
#' factor of its selection. The samples are not bound into one table and
#' their weights are not combined. A window of several occasions is
#' returned from a master, not from a program. The receipt of each sample
#' records its part of the occasion, so [write_design()] saves it alone and
#' [replay_design()] rebuilds it from the frame of its selection. A sample of
#' a master with several cohorts per panel has no receipt, and the master is
#' written instead (see "Selections").
#'
#' # Combining selections
#'
#' A program records when its selections are active, not how they relate.
#' Whether a unit could be selected into two selections depends on its
#' presence in each version of the frame, on its inclusion probability in a
#' draw that did not select it, and on the dependence between the draws,
#' which no receipt records. The weights of an occasion are therefore valid
#' within each selection, and [as_svydesign()] stops with an error on the
#' whole occasion.
#'
#' A refreshment selection drawn from a frame of births, the units that
#' entered the population since the previous version of the frame (Smith,
#' Lynn and Elliot 2009, section 2.4.2), shares no unit with the earlier
#' selections. Each unit belongs to one selection, and the weights
#' of the samples are valid for the combined set. When the selections are
#' also drawn independently, the total over the occasion is the sum of the
#' totals of its samples, and its variance is the sum of their variances, as
#' in the example. A mean or a ratio is computed from the combined totals of
#' its numerator and denominator, and linearization is one way to estimate
#' its variance. A refreshment selection drawn from the whole population of
#' a later version makes a unit present in both versions eligible for
#' selection in both frames. Overlapping selections require a multiple-frame
#' estimator, with the frame membership, inclusion probabilities or
#' dependence between draws that it uses.
#'
#' @param selections A named list of executed `tbl_sample` objects, one per
#'   selection. Each must be unmodified and a single replicate, and complete
#'   unless it is a master whose panels open several cohorts.
#' @param entry_period Integer vector of entry periods, named as
#'   `selections`. Required with a data-frame `schedule` and omitted with an
#'   `svyplan_schedule`.
#' @param schedule A data frame of the components active at each occasion,
#'   or an `svyplan_schedule` from [svyplan::design_schedule()].
#' @param through With an `svyplan_schedule`, the last period to register, or
#'   a period and a subround, `c(period = p, subround = s)`. Required with an
#'   `svyplan_schedule` and not used with a data-frame schedule.
#'
#' @return A `rotation_program`, an object whose fields are internal.
#'   [execute()] with `period` returns an occasion of it, a list of samples
#'   with one element per active selection.
#'
#' @examples
#' frame_1 <- data.frame(id = 1:200, value = rnorm(200))
#' ## Two panels, each active at two of the three occasions
#' startup_schedule <- data.frame(
#'   panel = rep(1:2, times = 3),
#'   period = rep(1:3, each = 2),
#'   active = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)
#' )
#' startup <- sampling_design() |>
#'   draw(n = 40) |>
#'   execute(frame_1, seed = 1, panels = startup_schedule)
#'
#' ## A refreshment selection drawn from the units that entered later
#' entrants <- data.frame(id = 201:260, value = rnorm(60))
#' period_2 <- sampling_design() |>
#'   draw(n = 12) |>
#'   execute(entrants, seed = 2)
#'
#' program <- rotation_program(
#'   selections = list(startup = startup, period_2 = period_2),
#'   entry_period = c(startup = 1, period_2 = 2),
#'   schedule = rbind(
#'     transform(startup_schedule, selection = "startup"),
#'     data.frame(
#'       selection = "period_2", panel = 1, period = 1:3,
#'       active = c(FALSE, TRUE, TRUE)
#'     )
#'   )
#' )
#' program
#'
#' occasion <- execute(program, period = 2)
#' occasion
#'
#' ## The selections share no unit and are drawn independently, so their
#' ## totals and variances add over the occasion
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   totals <- lapply(occasion, function(s) {
#'     survey::svytotal(~value, as_svydesign(s))
#'   })
#'   c(
#'     total = sum(vapply(totals, coef, numeric(1))),
#'     se = sqrt(sum(vapply(totals, vcov, numeric(1))))
#'   )
#' }
#'
#' @references
#' Smith, P., Lynn, P. and Elliot, D. (2009). Sample design for
#' longitudinal surveys. In Lynn, P. (ed.), *Methodology of Longitudinal
#' Surveys*, 21-33. Wiley.
#'
#' @seealso [execute()] for drawing a master and returning an occasion,
#'   [panel_assignment] for the division of one execution into panels.
#' @family panels and rotation
#' @export
rotation_program <- function(
  selections,
  entry_period = NULL,
  schedule = NULL,
  through = NULL
) {
  call <- current_env()
  selections <- check_selection_registry(selections, call = call)
  panels <- vapply(
    selections,
    function(x) selection_panel_count(x, call = call),
    integer(1)
  )
  if (is_svyplan_schedule(schedule)) {
    if (!is_null(entry_period)) {
      abort_samplyr(
        c(
          "{.arg entry_period} must be omitted with an {.cls svyplan_schedule}.",
          "i" = "The schedule contains the entry period of every selection."
        ),
        class = "samplyr_error_program_plan_argument",
        call = call
      )
    }
    plan <- normalize_plan_program(
      schedule,
      selections,
      panels,
      through,
      call = call
    )
    entry_period <- plan$entry_period
    schedule <- plan$schedule
  } else {
    if (!is_null(through)) {
      abort_samplyr(
        "{.arg through} is used only with an {.cls svyplan_schedule}.",
        class = "samplyr_error_program_plan_argument",
        call = call
      )
    }
    entry_period <- check_entry_periods(
      entry_period,
      names(selections),
      call = call
    )
    schedule <- normalize_program_schedule(
      schedule,
      panels,
      entry_period,
      call = call
    )
  }
  check_program_block_sizes(schedule, selections, call = call)
  check_cohort_selections(schedule, selections, entry_period, call = call)

  structure(
    list(
      selections = selections,
      entry_period = entry_period,
      schedule = schedule,
      panels = panels,
      occasions = program_occasions(schedule)
    ),
    class = "rotation_program"
  )
}

#' A program's occasions in order, one row each
#' @noRd
program_occasions <- function(schedule) {
  out <- unique(schedule[order(schedule$occasion), c("period", "subround")])
  rownames(out) <- NULL
  out
}

#' The last occasion a planning schedule registers, from `through`
#'
#' A period registers through its last subround, and `c(period = p,
#' subround = s)` through that subround.
#' @return The occasion number in the plan's order.
#' @noRd
plan_through_occasion <- function(plan, through, call = caller_env()) {
  horizon <- plan$horizon
  sub <- plan$subrounds
  # A named pair is read by its names, in either order.
  given <- names(through)
  named <- length(through) == 2L &&
    !is_null(given) &&
    setequal(given, c("period", "subround"))
  if (named) {
    through <- through[c("period", "subround")]
  }
  ok <- is.numeric(through) &&
    length(through) %in% 1:2 &&
    (length(through) == 1L || is_null(given) || named) &&
    !anyNA(through) &&
    is_integerish_numeric(through) &&
    all(through >= 1) &&
    through[[1L]] <= horizon &&
    (length(through) == 1L || through[[2L]] <= sub)
  if (!ok) {
    abort_samplyr(
      c(
        "{.arg through} must be one period from 1 to {horizon}, or a period
         and a subround, {.code c(period = p, subround = s)}.",
        if (sub > 1L) {
          c("i" = "Each period of this plan has {sub} subrounds.")
        }
      ),
      class = "samplyr_error_program_through",
      call = call
    )
  }
  period <- as.integer(through[[1L]])
  subround <- if (length(through) == 2L) as.integer(through[[2L]]) else sub
  (period - 1L) * sub + subround
}

#' Translate and reconcile a planning schedule
#' @noRd
normalize_plan_program <- function(
  plan,
  selections,
  panels,
  through,
  call = caller_env()
) {
  check_svyplan_schedule(plan, call = call)
  through <- plan_through_occasion(plan, through, call = call)

  planned <- plan$selections
  entry <- as.integer((planned$entry_period - 1L) * plan$subrounds + 1L)
  planned <- planned[entry <= through, , drop = FALSE]
  entry <- entry[entry <= through]
  required <- planned$selection
  supplied <- names(selections)
  missing <- setdiff(required, supplied)
  extra <- setdiff(supplied, required)
  unknown <- setdiff(extra, plan$selections$selection)
  future <- setdiff(extra, unknown)
  if (length(missing) > 0L || length(extra) > 0L) {
    abort_samplyr(
      c(
        "The selection registry must match the plan through occasion
         {through}.",
        "x" = if (length(missing) > 0L) "Missing: {missing}." else NULL,
        "x" = if (length(future) > 0L) "Entering later: {future}." else NULL,
        "x" = if (length(unknown) > 0L) "Not in the plan: {unknown}." else NULL
      ),
      class = "samplyr_error_program_plan_selections",
      call = call
    )
  }

  at <- match(supplied, planned$selection)
  planned_panels <- planned$panels[at]
  if (!identical(unname(panels), unname(planned_panels))) {
    abort_samplyr(
      c(
        "The executed selections do not have the panel counts in the plan.",
        "x" = "Planned: {setNames(planned_panels, supplied)}.",
        "x" = "Executed: {panels}."
      ),
      class = "samplyr_error_program_plan_panels",
      call = call
    )
  }

  selected <- vapply(
    selections,
    function(x) selection_issue_count(x, call = call),
    numeric(1)
  )
  planned_issue <- planned$integer_issue[at]
  mismatch <- selected != planned_issue
  if (any(mismatch)) {
    selection <- supplied[which(mismatch)[1L]]
    abort_samplyr(
      c(
        "The number of units selected does not match the integer solution of the plan.",
        "x" = "The plan gives {planned_issue[mismatch][1L]} units to selection
               {.val {selection}}, and {selected[mismatch][1L]} were selected."
      ),
      class = "samplyr_error_program_plan_count",
      call = call
    )
  }

  entry_period <- as.integer(planned$entry_period[at])
  names(entry_period) <- supplied
  grid <- plan$schedule
  # The plan numbers panels across the schedule, an execution from 1.
  grid$panel <- stats::ave(grid$panel, grid$selection, FUN = function(p) {
    match(p, sort(unique(p)))
  })
  translated <- grid[
    svyplan_draw_occasions(plan, grid) <= through &
      grid$selection %in% supplied,
    c("selection", "panel", "period", "subround", "active")
  ]
  translated <- normalize_program_schedule(
    translated,
    panels,
    entry_period,
    call = call
  )
  list(entry_period = entry_period, schedule = translated)
}

#' Count the assignment units represented by a selection receipt
#'
#' The plan figure this is compared against is `integer_issue`, which
#' svyplan computes as `panels * panel_issue`: the units issued to the field,
#' not the rows they expand to. Both branches count the same quantity.
#'
#' A selection drawn without panels has no assignment record. Its unit is
#' resolved as in an assignment, from the stage that would have had the
#' assignment, so clusters are counted for a clustered selection, not rows.
#' @noRd
selection_issue_count <- function(sample, call = caller_env()) {
  record <- selection_assignment(sample, "A rotation program", call = call)
  if (!is_null(record)) {
    return(sum(vapply(record$pools, function(pool) pool$size, numeric(1))))
  }

  # Default to the first executed assignment stage.
  executed <- get_stages_executed(sample)
  design <- get_design(sample)
  context <- panel_assignment_context(
    design,
    executed[[1L]],
    as.data.frame(sample),
    call = call
  )
  keys <- make_group_key(as.data.frame(sample), context$key_vars)
  as.double(length(unique(keys)))
}

#' @noRd
is_rotation_program <- function(x) {
  inherits(x, "rotation_program")
}

#' How many panels a selection was partitioned into
#'
#' A selection drawn without `panels` has one implicit panel covering all of it.
#' @noRd
selection_panel_count <- function(sample, call = caller_env()) {
  record <- selection_assignment(sample, "A rotation program", call = call)
  if (is_null(record)) 1L else as.integer(record$panels)
}

#' A selection's assignment record, read under the version it states
#'
#' A program is built from values of these records: the panel count used to
#' complete the schedule, and the `r_min` and `block_size` used to check its
#' declared sample sizes. Those values are defined by the recorded algorithm
#' and schema, so a selection whose record cannot be read by this version is
#' rejected when the program is declared rather than at its first occasion.
#' @noRd
selection_assignment <- function(sample, what, call = caller_env()) {
  prepare_panel_record(
    sample_panel_record(sample),
    what,
    call = call
  )
}

#' Every selection must be a separate, complete sample
#' @noRd
check_selection_registry <- function(selections, call = caller_env()) {
  if (!is.list(selections) || length(selections) == 0L) {
    abort_samplyr(
      "{.arg selections} must be a non-empty named list of executed samples.",
      class = "samplyr_error_program_selections",
      call = call
    )
  }
  names <- names(selections)
  if (is_null(names) || any(!nzchar(names)) || anyDuplicated(names) > 0) {
    abort_samplyr(
      c(
        "{.arg selections} must be named, with one distinct name per
         selection.",
        "i" = "The names are how the schedule refers to each selection."
      ),
      class = "samplyr_error_program_selection_names",
      call = call
    )
  }

  for (nm in names) {
    sample <- selections[[nm]]
    if (!is_tbl_sample(sample)) {
      abort_samplyr(
        "Selection {.val {nm}} is not an executed sample.",
        class = "samplyr_error_program_selections",
        call = call
      )
    }
    check_single_replicate(sample, "rotation_program", call = call)
    check_sample_unmodified(sample, "rotation_program", call = call)
    check_weight_contract_panel(sample, "rotation_program", call = call)

    if (!is_null(sample_occasion(sample))) {
      abort_samplyr(
        c(
          "Selection {.val {nm}} is an occasion, not a selection.",
          "i" = "Register the sample from which the occasion was returned."
        ),
        class = "samplyr_error_program_selection_is_occasion",
        call = call
      )
    }
    if (identical(sample_panel_record(sample)$certainty, "assigned")) {
      abort_samplyr(
        c(
          "Selection {.val {nm}} is divided into {.fn subrounds}, not into
           rotation groups.",
          "i" = "A subround is visited once, and its certainty units are
                 assigned like the other units, not kept in every occasion.",
          "i" = "Draw the selection with {.code panels = <count>} or a
                 schedule."
        ),
        class = "samplyr_error_program_subrounds",
        call = call
      )
    }
    remaining <- setdiff(
      seq_along(get_design(sample)$stages),
      get_stages_executed(sample)
    )
    # A master whose panels open several cohorts never closes.
    if (length(remaining) > 0 && !is_cohort_selection(sample)) {
      abort_samplyr(
        c(
          "Selection {.val {nm}} has unexecuted stages: {remaining}.",
          "i" = "Complete the design of the selection before registering it."
        ),
        class = "samplyr_error_program_selection_incomplete",
        call = call
      )
    }
  }
  selections
}

#' Is a selection a master whose panels open several cohorts?
#' @noRd
is_cohort_selection <- function(sample) {
  record <- sample_panel_record(sample)
  !is_null(record) &&
    schedule_has_cohorts(record$schedule) &&
    length(remaining_stages(sample)) > 0L
}

#' A cohort selection follows its own schedule
#'
#' Its occasions are read from the cohorts opened in its own schedule, so the
#' program must activate its panels where the master does, at the same periods
#' and subrounds, over the occasions the program declares. It enters at period
#' 1, where the two number occasions alike.
#' @noRd
check_cohort_selections <- function(
  schedule,
  selections,
  entry_period,
  call = caller_env()
) {
  for (nm in names(selections)) {
    sample <- selections[[nm]]
    if (!is_cohort_selection(sample)) {
      next
    }
    if (entry_period[[nm]] != 1L) {
      abort_samplyr(
        c(
          "Selection {.val {nm}} opens several cohorts per panel and must
           enter at period 1.",
          "x" = "It enters at period {entry_period[[nm]]}.",
          "i" = "The occasions of the selection are numbered from its first
                 period, which is period 1 of the program only for a selection
                 entering at period 1."
        ),
        class = "samplyr_error_program_cohort_schedule",
        call = call
      )
    }
    own <- sample_panel_record(sample)$schedule
    ours <- schedule[schedule$selection == nm, , drop = FALSE]
    key <- function(x) paste(x$panel, x$period, x$subround)
    at <- match(key(ours), key(own))
    differs <- (ours$active & is.na(at)) |
      (!is.na(at) & ours$active != own$active[at])
    if (any(differs)) {
      row <- ours[which(differs)[1L], ]
      abort_samplyr(
        c(
          "Selection {.val {nm}} has several cohorts per panel, and the
           schedule of the program does not activate its panels at the
           occasions where the schedule of the selection does.",
          "x" = "Panel {row$panel} at period {row$period}, subround
                 {row$subround}: active {row$active} in the program.",
          "i" = "Its occasions use the cohorts opened by its own schedule.
                 Give the rows of that schedule for it in the schedule of the
                 program."
        ),
        class = "samplyr_error_program_cohort_schedule",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' @noRd
check_entry_periods <- function(
  entry_period,
  selection_names,
  call = caller_env()
) {
  ok <- is.numeric(entry_period) &&
    !anyNA(entry_period) &&
    is_integerish_numeric(entry_period) &&
    all(entry_period >= 1)
  if (!ok) {
    abort_samplyr(
      "{.arg entry_period} must contain whole numbers of 1 or more, with no
       missing value.",
      class = "samplyr_error_program_entry_values",
      call = call
    )
  }
  names <- names(entry_period)
  if (is_null(names) || !setequal(names, selection_names)) {
    abort_samplyr(
      c(
        "{.arg entry_period} must name every selection, and only those.",
        "i" = "Selections: {selection_names}.",
        "x" = "Named: {names %||% character(0)}."
      ),
      class = "samplyr_error_program_entry_names",
      call = call
    )
  }
  out <- as.integer(entry_period[selection_names])
  names(out) <- selection_names
  out
}

#' Complete and check a program schedule against its registry
#'
#' A program schedule cannot be validated alone, because the panels of a
#' selection come from that selection's receipt, not from the schedule.
#' @noRd
normalize_program_schedule <- function(
  schedule,
  panels,
  entry_period,
  call = caller_env()
) {
  selection_names <- names(panels)
  subject <- schedule_subject("schedule")
  check_schedule_columns(schedule, subject, call = call)

  selection <- if ("selection" %in% names(schedule)) {
    as.character(schedule$selection)
  } else if (length(selection_names) == 1L) {
    # A selection-free schedule can name only one registered selection.
    rep(selection_names, nrow(schedule))
  } else {
    abort_samplyr(
      c(
        "A schedule for more than one selection requires a {.field selection}
         column.",
        "i" = "Registered selections: {selection_names}."
      ),
      class = "samplyr_error_schedule_columns",
      call = call
    )
  }

  panel <- schedule$panel
  active <- schedule_active_column(schedule, subject, call = call)

  check_schedule_integers(panel, "panel", "schedule", call = call)
  panel <- as.integer(panel)
  occasions <- schedule_occasions(schedule, subject, call = call)
  occasion <- occasions$occasion

  unknown <- setdiff(unique(selection), selection_names)
  if (length(unknown) > 0) {
    abort_samplyr(
      c(
        "The schedule names selections that are not registered.",
        "x" = "Unknown: {unknown}.",
        "i" = "Registered: {selection_names}."
      ),
      class = "samplyr_error_program_schedule_selection",
      call = call
    )
  }

  check_schedule_duplicates(
    paste(selection, panel, occasion, sep = "|"),
    subject,
    declares = "each panel of each selection once per period and subround",
    combination = cli::format_inline(
      "{.field selection}-{.field panel}-{.field period}-{.field subround}"
    ),
    call = call
  )

  n_occasions <- nrow(occasions$pairs)

  over <- panel > panels[selection]
  if (any(over)) {
    at <- which(over)[1L]
    abort_samplyr(
      c(
        "The schedule activates a panel a selection does not have.",
        "x" = "Selection {.val {selection[at]}} was drawn with
               {panels[[selection[at]]]} panel{?s}, and the schedule names panel
               {panel[at]}."
      ),
      class = "samplyr_error_program_schedule_panel",
      call = call
    )
  }

  n_periods <- max(occasions$pairs$period)
  outside <- entry_period > n_periods
  if (any(outside)) {
    abort_samplyr(
      c(
        "Every selection must enter within the declared periods.",
        "x" = "The schedule declares {n_periods} period{?s}, and
               {.val {names(entry_period)[outside][1]}} enters at period
               {entry_period[outside][1]}."
      ),
      class = "samplyr_error_program_entry_range",
      call = call
    )
  }

  grid <- expand.grid(
    panel = seq_len(max(panels)),
    selection = selection_names,
    occasion = seq_len(n_occasions),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  grid <- grid[grid$panel <= panels[grid$selection], , drop = FALSE]
  grid <- grid[
    order(grid$occasion, match(grid$selection, selection_names), grid$panel),
  ]
  grid <- grid[c("occasion", "selection", "panel")]
  rownames(grid) <- NULL
  grid$period <- occasions$pairs$period[grid$occasion]
  grid$subround <- occasions$pairs$subround[grid$occasion]

  grid$active <- schedule_grid_active(
    paste(grid$selection, grid$panel, grid$occasion, sep = "|"),
    paste(selection, panel, occasion, sep = "|"),
    active
  )

  early <- grid$active & grid$period < entry_period[grid$selection]
  if (any(early)) {
    at <- which(early)[1L]
    abort_samplyr(
      c(
        "A selection cannot be active before it enters.",
        "x" = "Selection {.val {grid$selection[at]}} enters at period
               {entry_period[[grid$selection[at]]]} and is active in period
               {grid$period[at]}."
      ),
      class = "samplyr_error_program_activation_before_entry",
      call = call
    )
  }

  check_schedule_idle_occasions(
    grid$active,
    grid$occasion,
    headline = "Every declared occasion must have at least one active
                component.",
    detail = "Nothing is active at {idle}.",
    extra = c(
      "i" = "A selection can be inactive at an occasion, but every
                     occasion requires an active selection."
    ),
    describe = function(idle) pair_phrase(occasions$pairs, idle),
    call = call
  )

  never <- vapply(
    split(grid$active, grid$selection)[selection_names],
    function(a) !any(a),
    logical(1)
  )
  if (any(never)) {
    abort_samplyr(
      c(
        "Every registered selection must be active at some declared
         occasion.",
        "x" = "Never active: {selection_names[never]}.",
        "i" = "Add its active occasions to the schedule, or remove it from
               {.arg selections}."
      ),
      class = "samplyr_error_program_idle_selection",
      call = call
    )
  }

  grid
}

#' The block size of a selection bounds the activations of its schedule
#'
#' The block size was fixed at the selection's draw from `r_min`, the
#' smallest number of panels active in its schedule at that time. With fewer
#' active panels in a program, fewer than two units per block remain in the
#' sample, so the activation has no within-block variance estimate although
#' its weights can still be computed. The program is rejected when it is
#' declared rather than at export.
#' @noRd
check_program_block_sizes <- function(
  schedule,
  selections,
  call = caller_env()
) {
  for (nm in names(selections)) {
    record <- selection_assignment(
      selections[[nm]],
      "A rotation program",
      call = call
    )
    if (is_null(record) || is_null(record$r_min)) {
      next
    }
    rows <- schedule[schedule$selection == nm, , drop = FALSE]
    per_occasion <- vapply(split(rows$active, rows$occasion), sum, integer(1))
    live <- per_occasion[per_occasion > 0L]
    short <- live[live < record$r_min]
    if (length(short) > 0) {
      occasion <- as.integer(names(short)[1L])
      abort_samplyr(
        c(
          "The schedule activates fewer panels of a selection than its blocks
           were built for.",
          "x" = "At occasion {occasion}, the schedule activates {short[[1]]}
                 panel{?s} of selection {.val {nm}}, and its assignment was built
                 for at least {record$r_min}.",
          "i" = "The block size, {record$block_size}, was fixed when the
                 selection was drawn. With fewer active panels, a block can
                 have fewer than two active units, and the variance within
                 the block cannot be estimated.",
          "i" = "Draw the selection again with a schedule whose occasion with
                 fewest active panels matches this one, or activate at least
                 {record$r_min} panels."
        ),
        class = "samplyr_error_program_block_size",
        call = call
      )
    }
  }
  invisible(NULL)
}

## Occasions of a program

#' Build one occasion over every selection with an active panel
#' @noRd
materialize_program_occasion <- function(
  program,
  occasion,
  frames,
  stages,
  seed,
  panels,
  panel_stage = NULL,
  small_pool = NULL,
  reps,
  frame_digest_given = FALSE,
  execution_environment,
  call = caller_env()
) {
  # Program occasions cannot revise frozen selection assignment policies.
  check_occasion_extra_arguments(
    frames = frames,
    stages = stages,
    seed = seed,
    panels = panels,
    panel_stage = panel_stage,
    small_pool = small_pool,
    reps = reps,
    frame_digest_given = frame_digest_given,
    selects = "components already assigned in the program",
    stored_with = "the program",
    call = call
  )
  occasion <- check_occasion_declared(occasion, program$schedule, call = call)

  schedule <- program$schedule
  digest <- rlang::hash(schedule)
  at_occasion <- schedule[schedule$occasion == occasion, , drop = FALSE]

  live <- list()
  for (nm in names(program$selections)) {
    active <- at_occasion$panel[
      at_occasion$selection == nm & at_occasion$active
    ]
    if (length(active) == 0L) {
      next
    }
    sample <- program$selections[[nm]]
    record <- selection_assignment(sample, "An activation", call = call)
    if (is_cohort_selection(sample)) {
      live[[nm]] <- cohort_component(
        sample,
        record,
        occasion,
        active,
        at_occasion,
        n_subrounds = max(schedule$subround),
        schedule_digest = digest,
        entry_period = as.integer(program$entry_period[[nm]]),
        selection = nm,
        execution_environment = execution_environment,
        call = call
      )
      next
    }
    visit_schedule <- program_visit_schedule(schedule, nm)
    live[[nm]] <- build_occasion_sample(
      source = sample,
      record = record,
      occasion = occasion,
      activation = activate_panels(sample, record, active, call = call),
      schedule_digest = digest,
      execution_environment = execution_environment,
      # A receipt contains no program, so the program's part of the occasion
      # is recorded, and replay_design() rebuilds the component from it.
      extra = list(
        selection = nm,
        entry_period = as.integer(program$entry_period[[nm]]),
        period = at_occasion$period[1L],
        subround = at_occasion$subround[1L],
        n_subrounds = max(schedule$subround),
        visits = visit_schedule$visit[match(
          paste(active, occasion),
          paste(visit_schedule$panel, visit_schedule$occasion)
        )]
      ),
      visit_schedule = visit_schedule
    )
  }

  new_rotation_occasion(live, occasion = occasion, program = program)
}

#' The component of a cohort selection at an occasion
#'
#' The selection's own schedule numbers occasions as the program does, so
#' the occasion is read from the cohorts opened up to then, as
#' `execute(master, period = p)` would, and keeps their visits. The program's
#' part is recorded as for any component.
#' @noRd
cohort_component <- function(
  sample,
  record,
  occasion,
  active,
  at_occasion,
  n_subrounds,
  schedule_digest,
  entry_period,
  selection,
  execution_environment,
  call = caller_env()
) {
  check_lone_occasions_active(record, list(active), list(1L), call = call)
  source <- occasion_draw_source(
    sample,
    record,
    occasion,
    remaining_stages(sample),
    call = call
  )
  activation <- activate_panels(source, record, active, call = call)
  build_occasion_sample(
    source = source,
    draws = occasion_draws(sample),
    record = record,
    occasion = occasion,
    activation = activation,
    schedule_digest = schedule_digest,
    execution_environment = execution_environment,
    extra = list(
      selection = selection,
      entry_period = entry_period,
      period = at_occasion$period[1L],
      subround = at_occasion$subround[1L],
      n_subrounds = n_subrounds,
      visits = occasion_row_visits(
        record$schedule,
        active,
        occasion,
        rep(FALSE, length(active))
      ),
      provisional = TRUE,
      master_stages = get_stages_executed(sample),
      realization = provisional_realization(sample, source)
    ),
    digest = readable_digest(occasion_rows_digest(sample, source))
  )
}

#' The visits of one selection under the program's schedule
#'
#' The program, not the selection's own record, decides when each of its
#' panels is active, so a panel's visit counts its active occasions of the
#' program up to this one.
#' @noRd
program_visit_schedule <- function(schedule, selection) {
  rows <- schedule[
    schedule$selection == selection,
    c("panel", "occasion", "active"),
    drop = FALSE
  ]
  rows <- rows[order(rows$panel, rows$occasion), , drop = FALSE]
  rows$visit <- stats::ave(
    as.integer(rows$active %in% TRUE),
    rows$panel,
    FUN = cumsum
  )
  rows$visit[!rows$active %in% TRUE] <- NA_integer_
  rows
}

#' An occasion of a program is a collection, not a sample
#'
#' Each component has a separate receipt and a separate exact activation
#' factor. By design, the components are not row-bound and their weights are
#' not combined: a unit eligible for two vintages could be selected in each,
#' and the union probability requires eligibility information absent from
#' every receipt.
#' @noRd
new_rotation_occasion <- function(selections, occasion, program) {
  at <- program$schedule[program$schedule$occasion == occasion, , drop = FALSE]
  structure(
    selections,
    period = at$period[1L],
    subround = at$subround[1L],
    n_subrounds = max(program$schedule$subround),
    entry_period = program$entry_period[names(selections)],
    schedule_digest = rlang::hash(program$schedule),
    class = "rotation_occasion"
  )
}

## Conversion

#' Row-bind a rotation occasion for fieldwork, not for estimation
#'
#' The result is a plain data frame with a `.selection` column, so it can be
#' used as the list of units to visit. It is deliberately not a `tbl_sample`:
#' its weights are those of each selection, the row set may contain a unit
#' once per selection that drew it, and whether the selections overlap at all is
#' not recorded in the program. Being a plain data frame is what
#' stops it reaching [as_svydesign()] as though it were one sample.
#'
#' @param x A rotation occasion.
#' @param ... Not used.
#' @return A plain data frame with a leading `.selection` column naming the
#'   selection of each row, followed by the columns of the selections. A unit
#'   drawn by several selections has one row for each, with that selection's
#'   weights.
#' @seealso [rotation_program()], and [execute()] with `period`, which
#'   returns the occasion.
#' @examples
#' frame <- data.frame(id = 1:100, value = rnorm(100))
#' startup <- sampling_design() |>
#'   draw(n = 20) |>
#'   execute(frame, seed = 1, panels = 2)
#' entrants <- data.frame(id = 101:130, value = rnorm(30))
#' refresh <- sampling_design() |>
#'   draw(n = 6) |>
#'   execute(entrants, seed = 2)
#' program <- rotation_program(
#'   selections = list(startup = startup, refresh = refresh),
#'   entry_period = c(startup = 1, refresh = 2),
#'   schedule = data.frame(
#'     selection = rep(c("startup", "startup", "refresh"), times = 2),
#'     panel = rep(c(1, 2, 1), times = 2),
#'     period = rep(1:2, each = 3),
#'     active = c(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
#'   )
#' )
#'
#' # The units to visit at period 2, one row per selection that drew them
#' visits <- as.data.frame(execute(program, period = 2))
#' table(visits$.selection)
#' @export
as.data.frame.rotation_occasion <- function(x, ...) {
  rlang::check_dots_empty()
  if (length(x) == 0L) {
    return(data.frame())
  }
  parts <- lapply(names(x), function(nm) {
    part <- as.data.frame(x[[nm]])
    cbind(.selection = rep(nm, nrow(part)), part, stringsAsFactors = FALSE)
  })
  out <- as.data.frame(dplyr::bind_rows(parts))
  rownames(out) <- NULL
  out
}

#' @export
as_svydesign.rotation_occasion <- function(x, ...) {
  abort_rotation_occasion_export("as_svydesign")
}

#' @export
as_svrepdesign.rotation_occasion <- function(x, ...) {
  abort_rotation_occasion_export("as_svrepdesign")
}

#' @noRd
abort_rotation_occasion_export <- function(fn_name, call = caller_env()) {
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not accept a rotation occasion, which is a list of
       samples, not one sample.",
      "i" = "Its selections come from different versions of the frame, and
             combining them requires the probability that a unit is selected
             into at least one selection, which no receipt records.",
      "i" = "Export each sample of the occasion separately, as in
             {.code as_svydesign(occasion[[\"<selection name>\"]])}."
    ),
    class = "samplyr_error_rotation_occasion_not_combinable",
    call = call
  )
}
