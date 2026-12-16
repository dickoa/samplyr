## Multi-period interchange

#' Stack periods or occasions into a long table
#'
#' @description
#' `stack_periods()` checks that two or more periods or occasions returned
#' by [execute()] come from one executed master, and binds them into one
#' long table, with one row per active master row in each element. The
#' table is the input of an analysis of change between periods or between
#' occasions. The estimator of change, and its conditions, depend on the
#' design and on the overlap, and are chosen in that analysis.
#'
#' Binding samples with `rbind()` does not make these checks. Two
#' executions of one design have the same `.sample_id` values, so samples
#' of different masters bind without an error, and a sample edited after
#' execution keeps a record that its rows no longer match.
#' `stack_periods()` stops with an error in both cases.
#'
#' @details
#' # Elements
#'
#' The elements are all whole periods, as returned by
#' `execute(master, period = 2)`, for change between periods, or all single
#' occasions, as returned by `execute(master, period = 2, subround = 1)`,
#' for change between subrounds. The two levels are not mixed, and the
#' `level` attribute of the result is `"period"` or `"occasion"`. On a
#' schedule without subrounds, a period is one occasion, and the level is
#' `"period"`.
#'
#' A whole period is accepted when each unit has one row in it, at its
#' subround. A period in which a panel is active at two subrounds has two
#' rows for each of its units, with the same key, and is rejected. So is a
#' period with several subrounds on a master with certainty units, which
#' are active at every occasion. Stack the occasions of such periods
#' instead. Other windows are rejected too, because their weights are
#' averaged over the window, which a `period` value would misdescribe.
#' [execute()] returns such a window as one sample. Each period or occasion
#' can be stacked once.
#'
#' # Columns
#'
#' Six columns are generated. Their names separate them from the columns a
#' later analysis could mistake them for.
#'
#' - `period` and `subround` give the occasion at which the row was
#'   observed. A row of a whole period keeps its subround.
#' - `master_id` is a unit key local to the master, from `.sample_id`. It
#'   matches units across the elements of one master and has no meaning
#'   outside it. It is not a population identifier, and it is not in
#'   general the primary sampling unit: the cluster variable of a clustered
#'   design is kept unchanged and is the one to pass as the cluster of a
#'   design.
#' - `panel` is the panel of the assignment unit of the row, the unit at the
#'   stage named by `panel_stage`. Several rows can have one panel, as the
#'   members of a rotating household under a retained primary unit have the
#'   panel of the household. A master drawn without panels has no occasion
#'   to stack.
#' - `visit` is the interview number of the unit within its cohort, from the
#'   schedule. Units active at every occasion, outside the rotation, have
#'   `NA`.
#' - `design_weight` is the design weight of the row in its element,
#'   activation factor included. It is not adjusted for nonresponse or
#'   calibrated, so it is not a final weight.
#'
#' The other columns of each element are kept unchanged, the strata and
#' cluster variables included. The internal columns of samplyr, such as
#' `.fpc_1`, are dropped. With selection with replacement, a population unit
#' can have several master rows, so a row is a selection, not always a
#' distinct unit. `master_id` is unique within an element. A data column
#' with one of the six generated names, such as a frame column `visit`,
#' must be renamed before stacking.
#'
#' # Masters drawn one occasion at a time
#'
#' A master whose later stages are drawn one occasion at a time can be
#' stacked, as a master whose panels open several cohorts always is. A
#' cohort keeps the `master_id` of its units over its visits, and the next
#' cohort of a panel has new values. `stack_periods()` stops with an error
#' when two elements use different draws of one cohort, as after a period
#' is drawn again with another seed, when some elements come from the
#' master before its draws were complete and others after, because
#' completing the draws numbers the units again, and when the elements use
#' occasions drawn into separate copies of one master, which number their
#' new units independently.
#'
#' # Change between periods
#'
#' The variance of a change between two periods is computed on the window
#' of both, exported by [as_svydesign()] by ultimate clusters with the quota
#' blocks and the activation sets as second-phase strata
#' ([panel_assignment]). The window averages its `M` occasions, so the
#' change is the window total of the outcome times `M / m2` in the later
#' period and `-M / m1` in the earlier, where `m1` and `m2` are the numbers
#' of occasions of each period. Periods of equal length give 2 and -2. With
#' one occasion in period 1 and two in period 2:
#'
#' ```r
#' both <- execute(master, period = c(1, 2))
#' both$change <- ifelse(both$.period == 2, 3 / 2, -3) * both$y
#' survey::svytotal(~change, as_svydesign(both))
#' ```
#'
#' Use the window for the variance of a change. A design built on the stack,
#' clustered by the primary units, must at least cross the strata with
#' `panel`, because without it the totals of different panels are mixed in
#' one stratum. Crossed with `panel`, it still omits the quota blocks
#' and the calibration of the window export, so its standard error differs
#' from that of the window, in either direction.
#'
#' `stack_periods()` computes no covariance, correlation or variance of
#' change, and does not reshape outcomes, so give the outcome one name in
#' every element before stacking. It does not accept the selections of a
#' [rotation_program()], because the identity of a unit across versions of
#' the frame is not established.
#'
#' @param ... Two or more periods or occasions returned from one master by
#'   [execute()], all whole periods or all single occasions.
#'
#' @return A tibble with `period`, `subround`, `master_id`, `panel`, `visit`
#'   and `design_weight` first, then the columns of the elements, with a
#'   `level` attribute. It is a tibble, not a `tbl_sample`, because it
#'   contains several realizations and repeats the unit key.
#'
#' @examples
#' rotation <- data.frame(
#'   panel = rep(1:4, times = 4),
#'   period = rep(1:4, each = 4),
#'   active = c(
#'     TRUE, TRUE, FALSE, FALSE,
#'     FALSE, TRUE, TRUE, FALSE,
#'     FALSE, FALSE, TRUE, TRUE,
#'     TRUE, FALSE, FALSE, TRUE
#'   )
#' )
#'
#' master <- sampling_design() |>
#'   draw(n = 40) |>
#'   execute(bfa_eas, seed = 2025, panels = rotation)
#'
#' stack_periods(execute(master, period = 1), execute(master, period = 2))
#'
#' @seealso [execute()] to return a period or an occasion, [as_svydesign()]
#'   for the export of each element and of a window, [joint_expectation()]
#'   with `period` for the overlap of two occasions.
#'
#' For the standard error of a change computed on the window and on the
#' stack, see
#' [Rotating panels and master samples](https://www.ahmadoudicko.com/sampling-design-r-book/chapters/20-panels-master-samples.html)
#' in the book *Survey Sampling Design with R*.
#'
#' @family panels and rotation
#' @export
stack_periods <- function(...) {
  occasions <- rlang::list2(...)
  check_stack_periods_inputs(occasions)
  call <- current_env()
  records <- lapply(occasions, stack_periods_provenance, call = call)
  level <- check_stack_periods_agreement(records)

  rows <- lapply(seq_along(occasions), function(i) {
    stack_periods_rows(occasions[[i]], records[[i]], call = call)
  })
  out <- vctrs::vec_rbind(!!!rows)
  attr(out, "level") <- level
  out
}

#' The provenance of one element, and the checks it must pass separately
#' @noRd
stack_periods_provenance <- function(occasion, call = caller_env()) {
  check_single_replicate(occasion, "stack_periods", call = call)
  check_sample_unmodified(
    occasion,
    "stack_periods",
    provisional_ok = TRUE,
    call = call
  )
  # Shared samples cannot also be occasions.

  # Reject occasions of several selections without an identity across them.
  if (!is_null(sample_occasion(occasion)$selection)) {
    abort_samplyr(
      c(
        "{.fn stack_periods} does not accept the selections of a rotation
         program.",
        "x" = "This sample is selection {.val {sample_occasion(occasion)$selection}} of a
               program.",
        "i" = "The identity of a unit across selections is not established, so units of
               different selections cannot be matched by {.field master_id}.",
        "i" = "If the master of the selection has the same schedule, return
               each occasion from it with {.code execute(master, period = p)}."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }

  # Require provenance before comparing occasions with each other.
  missing <- c(
    if (
      !identical(sample_prev_phase(occasion)$transition, "panel_activation")
    ) {
      "an activation link"
    },
    if (
      length(sample_occasion(occasion)$occasion) < 1L ||
        !is_integerish_numeric(sample_occasion(occasion)$occasion)
    ) {
      "its occasion identifiers"
    },
    if (is_null(sample_occasion(occasion)$master_digest)) {
      "a master fingerprint"
    },
    if (is_null(sample_occasion(occasion)$schedule_digest)) {
      "a schedule fingerprint"
    },
    if (is_null(sample_panel_record(occasion))) "a panel assignment record"
  )
  if (length(missing) > 0) {
    abort_samplyr(
      c(
        "A sample lacks the occasion record that {.fn stack_periods} checks.",
        "x" = "Missing: {missing}.",
        "i" = "Return the occasion from its master with
               {.code execute(master, period = p)}."
      ),
      class = "samplyr_error_stack_periods_provenance",
      call = call
    )
  }

  level <- stack_level(occasion)
  if (is_null(level)) {
    abort_samplyr(
      c(
        "{.fn stack_periods} stacks whole periods or single occasions.",
        "x" = "This sample combines {sample_occasion_phrase(occasion)}, which is
               neither a whole period with one row per unit nor one occasion.",
        "i" = "Stack its occasions, returned one by one with
               {.code execute(master, period = p, subround = s)}. For a window
               of several periods with one row per unit in each period, stack
               the periods, returned with {.code execute(master, period = p)}."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }

  master <- sample_prev_phase(occasion)$sample
  if (is_null(master)) {
    abort_samplyr(
      c(
        "{.fn stack_periods} requires the master of each element.",
        "x" = "The sample of {sample_occasion_phrase(occasion)} has no
               link to its master.",
        "i" = "Return it again from the master with
               {.code execute(master, {occasion_code(
               sample_panel_record(occasion)$schedule, sample_occasion(occasion)$occasion)})}."
      ),
      class = "samplyr_error_occasion_no_master",
      call = call
    )
  }
  check_occasion_master_identity(sample_occasion(occasion), master, call = call)
  prepare_panel_record(
    sample_panel_record(occasion),
    "A stacked table",
    call = call
  )

  list(
    occasion = sample_occasion(occasion)$occasion,
    level = level,
    period = sample_occasion(occasion)$period,
    subround = sample_occasion(occasion)$subround,
    master_digest = sample_occasion(occasion)$master_digest,
    schedule_digest = sample_occasion(occasion)$schedule_digest,
    algorithm = sample_panel_record(occasion)$algorithm,
    version = sample_panel_record(occasion)$version,
    unit = sample_panel_record(occasion)$unit,
    provisional = isTRUE(sample_occasion(occasion)$provisional),
    realization = sample_occasion(occasion)$realization
  )
}

#' @noRd
check_stack_periods_inputs <- function(occasions, call = caller_env()) {
  if (length(occasions) < 2L) {
    abort_samplyr(
      c(
        "{.fn stack_periods} stacks two or more periods or occasions.",
        "x" = "{length(occasions)} {?was/were} given.",
        "i" = "A single element is already a sample. Use it directly, or export
               it with {.fn as_svydesign}."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }

  bad <- which(
    !vapply(
      occasions,
      function(w) {
        is_tbl_sample(w) && !is_null(sample_occasion(w))
      },
      logical(1)
    )
  )
  if (length(bad) > 0) {
    abort_samplyr(
      c(
        "{.fn stack_periods} accepts periods or occasions returned by {.fn execute}.",
        "x" = if (length(bad) == 1L) {
          "Argument {bad} is not a period or an occasion returned by {.fn execute}."
        } else {
          "Arguments {bad} are not periods or occasions returned by {.fn execute}."
        },
        "i" = "A period is returned by {.code execute(master, period = p)}."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }
  invisible(NULL)
}

#' Every element must describe the same realization of the same master
#' @noRd
check_stack_periods_agreement <- function(records, call = caller_env()) {
  # `toString()` safely describes malformed non-scalar legacy fields.
  disagree <- function(field) {
    values <- unique(vapply(
      records,
      function(r) {
        value <- r[[field]]
        if (is_null(value) || length(value) == 0L) {
          NA_character_
        } else {
          toString(as.character(value))
        }
      },
      character(1)
    ))
    length(values) > 1L
  }
  provisional <- vapply(records, function(r) isTRUE(r$provisional), logical(1))
  if (any(provisional) && !all(provisional)) {
    abort_samplyr(
      c(
        "Every element must come from one state of the master.",
        "x" = "Some were returned while the later stages of the master were drawn
               one occasion at a time, and others after the draws were
               complete.",
        "i" = "Completing the draws numbers the units again, so return every
               element from the same master."
      ),
      class = "samplyr_error_occasion_master_mismatch",
      call = call
    )
  }
  # A provisional element's fingerprint describes its own rows. The first
  # stages of the master and the recorded draws identify the realization.
  same_master <- if (all(provisional)) {
    !disagree_realization(records)
  } else {
    !disagree("master_digest")
  }
  differing <- c(
    if (!same_master) "the master they were activated from",
    if (disagree("schedule_digest")) "their rotation schedule",
    if (disagree("algorithm")) "their assignment algorithm",
    if (disagree("version")) "their assignment record version",
    if (disagree("unit")) "their assignment unit"
  )
  if (length(differing) > 0) {
    abort_samplyr(
      c(
        "Every element must come from one execution of one master.",
        "x" = "These samples differ on {differing}.",
        "i" = "Two executions of one design have the same
               {.field .sample_id} values, so stacking them would match
               different units."
      ),
      class = "samplyr_error_occasion_master_mismatch",
      call = call
    )
  }

  if (all(provisional) && diverged_draws(records)) {
    abort_samplyr(
      c(
        "Every element must come from one sequence of draws of the master.",
        "x" = "They use occasions drawn into separate copies of the master,
               which number their units independently.",
        "i" = "Draw each occasion into the master returned by the previous draw,
               and return every element from the last master."
      ),
      class = "samplyr_error_occasion_master_mismatch",
      call = call
    )
  }

  levels <- unique(vapply(records, function(r) r$level, character(1)))
  if (length(levels) > 1L) {
    abort_samplyr(
      c(
        "{.fn stack_periods} stacks elements at one level.",
        "x" = "It was given whole periods and single occasions together.",
        "i" = "Stack the periods, or stack the occasions."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }
  labels <- vapply(
    records,
    function(r) {
      if (identical(levels, "period")) {
        paste("period", unique(r$period))
      } else {
        paste0("period ", r$period, " subround ", r$subround)
      }
    },
    character(1)
  )
  if (anyDuplicated(labels) > 0) {
    repeated <- unique(labels[duplicated(labels)])
    abort_samplyr(
      c(
        "Each period or occasion can be stacked once.",
        "x" = "{repeated} {?was/were} given more than once."
      ),
      class = "samplyr_error_stack_periods_input",
      call = call
    )
  }
  levels
}

#' Do provisional elements read different realizations?
#'
#' They agree when their masters' first stages agree and every draw that
#' two of them read is the same draw.
#' @noRd
disagree_realization <- function(records) {
  masters <- unique(lapply(records, function(r) r$realization$master))
  if (length(masters) != 1L || is_null(masters[[1L]])) {
    return(TRUE)
  }
  draws <- unlist(lapply(records, function(r) r$realization$draws))
  any(vapply(
    split(unname(draws), names(draws)),
    function(d) {
      length(unique(d)) > 1L
    },
    logical(1)
  ))
}

#' Do provisional elements read draws of separate copies of a master?
#'
#' One master contains every draw they read when the elements could all have
#' been read from one copy. Otherwise two of the draws may have given the
#' same number to different units.
#' @noRd
diverged_draws <- function(records) {
  read <- unique(unname(unlist(lapply(records, function(r) {
    r$realization$draws
  }))))
  !any(vapply(
    records,
    function(r) {
      all(read %in% r$realization$history)
    },
    logical(1)
  ))
}

#' The level at which an occasion returned by execute() enters a stack
#'
#' `"period"` for an entire period read once per unit, or for one occasion of
#' a period that has only one, `"occasion"` for one subround of a period
#' with several, and `NULL` for any other window.
#' @noRd
stack_level <- function(occasion) {
  schedule <- sample_panel_record(occasion)$schedule
  occasions <- sample_occasion(occasion)$occasion
  if (is_null(schedule) || length(occasions) == 0L) {
    return(NULL)
  }
  pairs <- grid_pairs(schedule)
  period <- unique(pairs$period[occasions])
  if (length(period) != 1L) {
    return(NULL)
  }
  whole <- identical(which(pairs$period == period), sort(occasions))
  active <- schedule$panel[schedule$active & schedule$occasion %in% occasions]
  # A unit kept in every occasion, as a certainty unit, is read once per
  # occasion, so its rows repeat.
  once <- length(occasions) == 1L ||
    (!anyDuplicated(active) && !anyDuplicated(occasion[[".sample_id"]]))
  if (whole && once) {
    return("period")
  }
  if (length(occasions) == 1L) "occasion"
}

#' @noRd
stack_periods_columns <- c(
  "period",
  "subround",
  "master_id",
  "panel",
  "visit",
  "design_weight"
)

#' One element's rows, with the generated columns in front
#' @noRd
stack_periods_rows <- function(occasion, record, call = caller_env()) {
  data <- as.data.frame(occasion)
  carried <- setdiff(names(data), samplyr_internal_cols(data))

  # Reject names equal to the generated interchange columns.
  clash <- intersect(carried, stack_periods_columns)
  if (length(clash) > 0) {
    abort_samplyr(
      c(
        "{.fn stack_periods} generates columns that a sample already has as
         data columns.",
        "x" = "Conflicting: {.field {clash}}.",
        "i" = "The generated names are {.field {stack_periods_columns}}. Rename
               the data columns before stacking. {.fn execute} accepts them,
               because none is a reserved name of samplyr."
      ),
      class = "samplyr_error_stack_periods_columns",
      call = call
    )
  }

  observed <- function(column, value) {
    if (column %in% names(data)) {
      as.integer(data[[column]])
    } else {
      rep(as.integer(value), nrow(data))
    }
  }
  generated <- tibble::tibble(
    period = observed(".period", record$period),
    subround = observed(".subround", record$subround),
    master_id = data$.sample_id,
    # Keep an explicit missing-panel guard for future cohort support.
    panel = if (is_null(data$.panel)) {
      rep(NA_integer_, nrow(data))
    } else {
      as.integer(data$.panel)
    },
    visit = if (is_null(data$.visit)) {
      rep(NA_integer_, nrow(data))
    } else {
      as.integer(data$.visit)
    },
    design_weight = data$.weight
  )
  vctrs::vec_cbind(generated, tibble::as_tibble(data[, carried, drop = FALSE]))
}
