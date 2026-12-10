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
#' A stage that is not the last keeps one row per sampled unit. A next
#' stage drawn from the previous phase's rows reads each row's own weight
#' again. One drawn from a separate listing has only this value to go on.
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

#' Refuse a stage frame that cannot give its rows their phase weight
#'
#' A stage drawn from the previous phase's sample gives each row the weight
#' of its own phase-1 row. A separate listing has no such link, so its rows
#' take the weight of the parent unit they were listed under. That is one
#' value only when the previous phase gave every row of the parent the same
#' weight.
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
      "This stage's frame does not say which previous-phase row each of
       its rows comes from.",
      "x" = if (length(join_vars) > 0L) {
        "The previous phase gave rows of the same {.field {join_vars}}
         different weights, so a listed row has no single phase weight."
      } else {
        "The previous phase gave its rows different weights, so a listed
         row has no single phase weight."
      },
      "i" = "Draw the stage from the previous phase's sample, whose rows
             carry their own weight, or from a listing of units the previous
             phase weighted alike."
    ),
    class = "samplyr_error_phase_key_ambiguous",
    call = call
  )
}

#' Refuse a weight that left the numeric range when its stages multiplied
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
      "The weights of {sum(bad)} selected row{?s} cannot be stored as a
       number.",
      "x" = "The product of the row's stage and phase weights is outside
             the range of a double.",
      "i" = "Each stage's weight is valid on its own. Check the measures
             of size, rates and permanent random numbers that give a unit a
             chance this small."
    ),
    class = "samplyr_error_compound_weight",
    call = call
  )
}
