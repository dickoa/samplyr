#' Compound weights by joining on shared variables
#' @noRd
compound_by_join <- function(
  result,
  previous_sample,
  join_vars,
  carry_cols,
  call = caller_env()
) {
  carry_cols_to_select <- setdiff(carry_cols, join_vars)
  if ("._prev_phase_weight" %in% carry_cols_to_select) {
    check_phase_weight_per_parent(previous_sample, join_vars, call = call)
  }

  # Do not collide with a user `.prev_weight` column.
  prev_weight <- free_column_name(result, ".prev_weight")

  prev_data <- previous_sample |>
    distinct(across(all_of(join_vars)), .keep_all = TRUE) |>
    select(
      all_of(join_vars),
      all_of(carry_cols_to_select),
      all_of(".weight")
    )
  names(prev_data)[names(prev_data) == ".weight"] <- prev_weight

  n_before <- nrow(result)
  out <- left_join(result, prev_data, by = join_vars)

  # Every selected row must match one parent weight.
  if (nrow(out) != n_before || anyNA(out[[prev_weight]])) {
    abort_internal(
      c(
        "Stage weights could not be compounded onto every selected row.",
        "i" = "Joined on {.field {join_vars}}."
      )
    )
  }

  out[[".weight"]] <- out[[".weight"]] * out[[prev_weight]]
  out[[prev_weight]] <- NULL
  out
}

#' Compound weights by broadcasting first-row values
#' @noRd
compound_broadcast <- function(
  result,
  previous_sample,
  carry_cols,
  call = caller_env()
) {
  if ("._prev_phase_weight" %in% carry_cols) {
    check_phase_weight_per_parent(previous_sample, character(0), call = call)
  }
  for (col in carry_cols) {
    result[[col]] <- previous_sample[[col]][1]
  }
  result$.weight <- result$.weight * previous_sample$.weight[1]
  result
}

#' Compound current-stage weights with previous-stage weights
#' @noRd
compound_stage_weights <- function(
  result,
  previous_sample,
  parent_vars = character(0),
  call = caller_env()
) {
  carry_cols <- find_carry_forward_cols(previous_sample)
  # Avoid duplicate transient ancestry columns.
  if ("._prev_phase_weight" %in% names(result)) {
    carry_cols <- setdiff(carry_cols, "._prev_phase_weight")
  }

  # Use ancestry resolved by the stage transition.
  join_vars <- parent_vars
  prev_draw_cols <- stage_columns(names(previous_sample), "draw")
  if (
    length(join_vars) > 0 &&
      length(prev_draw_cols) > 0 &&
      all(prev_draw_cols %in% names(result))
  ) {
    join_vars <- c(join_vars, prev_draw_cols)
  }

  if (length(join_vars) > 0) {
    compound_by_join(
      result,
      previous_sample,
      join_vars,
      carry_cols,
      call = call
    )
  } else {
    compound_broadcast(result, previous_sample, carry_cols, call = call)
  }
}

#' A sampled unit's previous-phase weight, or NA when its rows differ
#'
#' A stage that is not the last keeps one row per sampled unit. At a next
#' stage drawn from the previous phase's rows, the weight of each row is read
#' again. A stage drawn from a separate listing has only this value.
#' @noRd
unit_phase_weight <- function(result, frame, unit_vars) {
  if (
    !all(c("._prev_phase_weight", unit_vars) %in% names(result)) ||
      !"._prev_phase_weight" %in% names(frame)
  ) {
    return(result)
  }
  rows <- unique(as.data.frame(frame)[c(unit_vars, "._prev_phase_weight")])
  mixed <- unique(rows[duplicated(rows[unit_vars]), unit_vars, drop = FALSE])
  if (nrow(mixed) > 0L) {
    hit <- vctrs::vec_in(result[unit_vars], mixed)
    result$._prev_phase_weight[hit] <- NA_real_
  }
  result
}

#' Stop with an error for a stage frame without a phase weight for each row
#'
#' At a stage drawn from the previous phase's sample, each row has the weight
#' of its phase-1 row. A separate listing has no such link, so its rows have
#' the weight of their parent unit. That weight is a single value only when
#' every row of the parent has the same weight in the previous phase.
#' @noRd
check_phase_weight_per_parent <- function(
  previous_sample,
  join_vars,
  call = caller_env()
) {
  keys <- unique(as.data.frame(previous_sample)[
    c(join_vars, "._prev_phase_weight")
  ])
  single <- !anyNA(keys$._prev_phase_weight) &&
    if (length(join_vars) > 0L) {
      !anyDuplicated(keys[join_vars])
    } else {
      nrow(keys) <= 1L
    }
  if (single) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The rows of this stage's frame cannot be linked to one previous-phase
       weight each.",
      "x" = if (length(join_vars) > 0L) {
        "In the previous phase, rows with the same {.field {join_vars}} have
         different weights, so a listed row has no single phase weight."
      } else {
        "In the previous phase, the rows have different weights, so a listed
         row has no single phase weight."
      },
      "i" = "Draw the stage from the previous-phase sample, where each row has
             its own weight, or from a listing of units with equal
             previous-phase weights."
    ),
    class = "samplyr_error_phase_key_ambiguous",
    call = call
  )
}

#' Stop with an error for a weight outside the numeric range after the
#' product over stages
#'
#' Each stage's weight is finite and positive, but their product across
#' stages or phases can overflow to infinity or underflow to zero.
#' @noRd
check_compound_weights <- function(weight, call = caller_env()) {
  bad <- !is.finite(weight) | weight <= 0
  if (!any(bad)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The weights of {sum(bad)} selected row{?s} are outside the range of a
       double.",
      "x" = "Each is the product of the row's stage and phase weights, and the
             product overflows or underflows although each factor is finite.",
      "i" = "Check the stage and phase weights of these rows for extreme
             values."
    ),
    class = "samplyr_error_compound_weight",
    call = call
  )
}
