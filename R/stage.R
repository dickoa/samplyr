#' Label the first stage or start the next stage
#'
#' `add_stage()` starts a new stage of a multi-stage design, or labels the
#' empty first stage. It separates
#' two stages and does not enclose one. The specification of the stage
#' follows `add_stage()`, with the same functions as for the first stage.
#'
#' @param .data A `sampling_design` object.
#' @param label Optional character string labeling the stage, such as
#'   `"Schools"` or `"Households"`. The label is printed with the design and
#'   used in messages.
#'
#' @return A modified `sampling_design` object with a new stage, or with its
#'   empty first stage labeled.
#'
#' @details
#' # Multi-stage design structure
#'
#' In a multi-stage design, units are selected within the units selected at
#' the stage above. Primary sampling units (PSUs), such as schools, are
#' selected at stage 1, secondary units, such as classrooms, within the
#' selected PSUs at stage 2, and so on. Each stage has its own
#' stratification ([stratify_by()]), clustering ([cluster_by()]), and
#' selection method and sample size ([draw()]).
#'
#' # Design patterns
#'
#' Omit `add_stage()` in a single-stage design:
#' ```r
#' sampling_design() |>
#'   stratify_by(...) |>
#'   draw(...)
#' ```
#'
#' In a design with more than one stage, start every stage with a labeled
#' `add_stage()`, the first included. The first call is optional, because
#' [sampling_design()] starts stage 1, and a design written without it
#' selects the same units with the same weights. With it, the start of the
#' first stage is visible and the stage has a name.
#' ```r
#' sampling_design() |>
#'   add_stage(label = "Stage 1") |>
#'     cluster_by(...) |>
#'     draw(...) |>
#'   add_stage(label = "Stage 2") |>
#'     cluster_by(...) |>
#'     draw(...) |>
#'   add_stage(label = "Stage 3") |>
#'     draw(...)
#' ```
#'
#' # Validation rules
#'
#' - Each stage must end with [draw()] before the next `add_stage()` or
#'   [execute()].
#' - [draw()] closes a stage, and [stratify_by()], [cluster_by()] or a second
#'   [draw()] cannot follow it. Extend a complete design, including one from
#'   [read_design()] or [get_design()], with `add_stage()`. The reason is given
#'   in [sampling_design()].
#' - On an empty initial stage without a label, `add_stage()` uses that
#'   stage instead of adding one, so repeated calls without a label add no
#'   empty stage. A stage with a label or a specification must end with
#'   [draw()] before another stage is added.
#' - [cluster_by()] is optional at a last stage that selects elements, such
#'   as households.
#'
#' # Execution
#'
#' A multi-stage design can be executed with one frame that contains every
#' stage, with one frame per stage, or one stage at a time with the `stages`
#' argument of [execute()], whose help page gives the details.
#'
#' @examples
#' ## Two-stage design: districts, then EAs
#' zwe_frame <- zwe_eas |>
#'   dplyr::mutate(district_hh = sum(households), .by = district)
#'
#' sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 20, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 10) |>
#'   execute(zwe_frame, seed = 123)
#'
#' ## Two-stage design with stratification at stage 1, at least one district
#' ## per province
#' sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     stratify_by(province, alloc = "proportional") |>
#'     cluster_by(district) |>
#'     draw(n = 20, min_n = 1, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 5) |>
#'   execute(zwe_frame, seed = 1234)
#'
#' ## Two-stage stratified cluster sample with a synthetic household listing:
#' ## EAs by systematic PPS on a frame sorted by province and commune, then
#' ## households by systematic selection from the listing
#' household_design <- sampling_design(title = "Household Survey") |>
#'   add_stage(label = "Enumeration Areas") |>
#'     stratify_by(region, urban_rural) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 3, method = "pps_systematic", mos = households,
#'          control = c(province, commune)) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 15, method = "systematic")
#' ea_sample <- execute(household_design, bfa_eas, stages = 1, seed = 2026)
#' # One row per selected EA
#' eas <- unique(as.data.frame(ea_sample)[c("ea_id", "households")])
#' listing <- data.frame(ea_id = rep(eas$ea_id, eas$households))
#' listing$hh_id <- ave(listing$ea_id, listing$ea_id, FUN = seq_along)
#' household_sample <- execute(ea_sample, listing, seed = 2027)
#' head(as.data.frame(household_sample)[c("ea_id", "hh_id", ".weight")])
#'
#' ## Partial execution: stage 1 only
#' design <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 10, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 12)
#'
#' selected_eas <- execute(design, bfa_eas, stages = 1, seed = 1)
#' nrow(selected_eas)
#'
#' @seealso
#' [sampling_design()] for creating designs,
#' [draw()] for completing stages,
#' [execute()] for running multi-stage designs
#'
#' @family design specification
#' @export
add_stage <- function(.data, label = NULL) {
  if (is.data.frame(.data)) {
    abort_frame_misplaced("add_stage")
  }
  if (!is_sampling_design(.data)) {
    abort_samplyr(
      "{.arg .data} must be a {.cls sampling_design} object",
      class = "samplyr_error_design_expected"
    )
  }

  if (!is_null(label)) {
    if (!is_character(label) || length(label) != 1) {
      abort_samplyr(
        "{.arg label} must be a single character string",
        class = "samplyr_error_design_argument"
      )
    }
    if (is.na(label) || !nzchar(label)) {
      abort_samplyr(
        c(
          "{.arg label} must not be missing or empty.",
          "i" = "Leave {.arg label} as {.code NULL} for a stage without one."
        ),
        class = "samplyr_error_design_argument"
      )
    }
  }

  current <- .data$current_stage

  if (current >= 1) {
    current_stage <- .data$stages[[current]]

    stage_is_empty <- is_null(current_stage$strata) &&
      is_null(current_stage$clusters) &&
      is_null(current_stage$draw_spec) &&
      is_null(current_stage$label)

    if (stage_is_empty) {
      .data$stages[[current]] <- new_sampling_stage(label = label)
      return(.data)
    }

    if (is_null(current_stage$draw_spec)) {
      stage_label <- current_stage$label %||% paste("Stage", current)
      abort_samplyr(
        c(
          "{.val {stage_label}} must end with {.fn draw} before {.fn add_stage}.",
          "i" = "Add {.fn draw} to {.val {stage_label}}, then call {.fn add_stage}."
        ),
        class = "samplyr_error_stage_incomplete"
      )
    }
  }

  new_stage <- new_sampling_stage(label = label)
  .data$stages <- c(.data$stages, list(new_stage))
  .data$current_stage <- length(.data$stages)
  .data$validated <- FALSE
  .data
}

#' Stop with an error for a specification verb on a stage that `draw()` has
#' closed
#'
#' `draw()` reads the stage's strata and clusters when it is called: whether
#' a scalar `n` is per stratum or a total, whether a named `n` matches the
#' strata, and how an svyplan plan is read. A verb added afterwards would make
#' that reading obsolete. `draw(n = plan) |> stratify_by(region)` would use a
#' plan's total in every region. The same applies to a design from
#' `read_design()` or `get_design()`, whose current stage is its last, drawn
#' one.
#' @noRd
check_stage_open <- function(.data, verb, call = caller_env()) {
  current <- .data$current_stage
  if (current < 1 || current > length(.data$stages)) {
    return(invisible(NULL))
  }
  stage <- .data$stages[[current]]
  if (is_null(stage$draw_spec)) {
    return(invisible(NULL))
  }
  label <- stage$label %||% paste("Stage", current)
  reason <- if (identical(verb, "draw")) {
    c(
      "x" = "A stage has one {.fn draw}.",
      "i" = "Call {.fn add_stage} first to specify the next stage."
    )
  } else {
    c(
      "x" = "{.fn draw} reads a stage's strata and clusters when it is
             called, so {.fn {verb}} cannot follow it.",
      "i" = "Call {.fn {verb}} before {.fn draw} in the stage it belongs to,
             or call {.fn add_stage} first to specify the next stage."
    )
  }
  abort_samplyr(
    c("{.val {label}} is closed: it already has {.fn draw}.", reason),
    class = "samplyr_error_stage_closed",
    call = call
  )
}
