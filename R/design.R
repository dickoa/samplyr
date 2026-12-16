#' Create a sampling design
#'
#' `sampling_design()` creates an empty sampling design. Use [stratify_by()],
#' [cluster_by()], [draw()] and [add_stage()] to specify the design, and
#' [execute()] to select units from a frame.
#'
#' @param title Optional character string, the title of the design. It is
#'   printed with the design and stored in the design file.
#'
#' @return A `sampling_design` object, to pipe to the other design
#'   functions.
#'
#' @details
#' A design is specified separately from the frame and from its execution.
#' It states how units are selected, not the frame they are selected from.
#' The same design can therefore be executed on different frames, executed
#' one stage at a time, checked with [validate_frame()] before selection,
#' and saved with [write_design()].
#'
#' @section Design flow:
#' A design is a sequence of stages, and each stage is written in this
#' order:
#'
#' 1. [stratify_by()] and [cluster_by()], each optional and used at most once,
#'    in either order.
#' 2. [draw()], required, which closes the stage.
#'
#' [add_stage()] then starts the next stage, and [execute()] selects the
#' sample. Omit `add_stage()` in a single-stage design.
#' ```r
#' sampling_design() |>
#'   stratify_by(...) |>
#'   cluster_by(...) |>
#'   draw(...) |>
#'   execute(frame)
#' ```
#'
#' [draw()] reads the strata and clusters of the stage when it is called. They
#' determine which forms of `n`, `frac` and the certainty thresholds are valid,
#' whether `min_n` and `max_n` apply, and how an svyplan plan is read. After the
#' [draw()] of a stage, [stratify_by()], [cluster_by()] or a second [draw()] on
#' that stage stops with an error. In a design restored with [read_design()],
#' complete an unfinished stage with [draw()], and use [add_stage()] once the
#' last stage is complete. The last stage of a design from [get_design()] is
#' complete, so extend that design with [add_stage()].
#'
#' @examples
#' ## Simple random sample of 100 EAs
#' sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 1)
#'
#' ## Stratified sample with proportional allocation
#' sampling_design(title = "Burkina Faso EA Survey") |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 400) |>
#'   execute(bfa_eas, seed = 2)
#'
#' ## Two-stage cluster sample of districts and EAs
#' zwe_frame <- zwe_eas |>
#'   dplyr::mutate(district_hh = sum(households), .by = district)
#'
#' sampling_design(title = "Zimbabwe Household Health Survey") |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 20, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 10) |>
#'   execute(zwe_frame, seed = 3)
#'
#' @seealso
#' [stratify_by()] for defining strata,
#' [cluster_by()] for defining clusters,
#' [draw()] for specifying selection parameters,
#' [add_stage()] for multi-stage designs,
#' [execute()] for running designs
#'
#' @family design specification
#' @export
sampling_design <- function(title = NULL) {
  if (is.data.frame(title)) {
    abort_frame_misplaced("sampling_design")
  }
  if (!is_null(title) && !is_character(title)) {
    abort_samplyr(
      "{.arg title} must be a character string or NULL",
      class = "samplyr_error_design_argument"
    )
  }

  if (!is_null(title) && length(title) != 1) {
    abort_samplyr(
      "{.arg title} must be a single string, not a vector of length {length(title)}",
      class = "samplyr_error_design_argument"
    )
  }

  if (!is_null(title) && (is.na(title) || !nzchar(title))) {
    abort_samplyr(
      c(
        "{.arg title} must not be missing or empty.",
        "i" = "Leave {.arg title} as {.code NULL} for a design without one."
      ),
      class = "samplyr_error_design_argument"
    )
  }

  design <- new_sampling_design(
    title = title,
    stages = list(),
    current_stage = 0L,
    validated = FALSE
  )

  design$stages <- list(new_sampling_stage())
  design$current_stage <- 1L

  validate_sampling_design(design)
}

#' Stop with an error for a frame passed in place of the design
#'
#' A design is built without its frame, and the frame is passed to
#' `execute()`. The three common mistakes, `sampling_design(frame)`,
#' `frame |> draw()` and `execute(frame, design)`, each stop with an error
#' that identifies the mistake.
#' @noRd
abort_frame_misplaced <- function(
  verb,
  design_given = FALSE,
  call = caller_env()
) {
  what <- if (identical(verb, "sampling_design")) {
    "{.fn sampling_design} accepts a title, not a frame."
  } else if (identical(verb, "execute")) {
    "{.fn execute} requires the design first and the frame after it."
  } else {
    "{.fn {verb}} accepts a design, not a frame."
  }
  fix <- if (identical(verb, "execute") && design_given) {
    "Swap them: {.code execute(design, frame)}."
  } else {
    "Build the design with {.fn sampling_design} and the verbs, then pass
     the frame to {.fn execute}: {.code sampling_design() |> draw(n = 100)
     |> execute(frame)}."
  }
  abort_samplyr(
    c(what, "i" = fix),
    class = "samplyr_error_frame_misplaced",
    call = call
  )
}

#' Does the design alone prove that every unit is selected at a stage?
#'
#' A fraction of one, as one value or as a table of ones, with a fixed-size
#' draw without replacement and no cap on the sample size. A named `n` or an
#' `n` table covers every stratum of the frame, so one whose entries are all
#' `Inf` selects every unit too, regardless of the method
#' (`check_take_all()`). For a finite size only the frame can show it.
#' @noRd
design_takes_every_unit <- function(draw) {
  if (all(design_whole_pools(draw) %||% FALSE)) {
    return(TRUE)
  }
  frac <- draw$frac
  if (is.data.frame(frac)) {
    frac <- frac$frac
  }
  is.numeric(frac) &&
    length(frac) > 0L &&
    all(frac == 1) &&
    is_null(draw$max_n) &&
    is_wor_method(draw) &&
    !is_random_size_method(draw)
}

#' The pools that a stage's named `n` or `n` table declares as take-all
#'
#' One flag per entry, `TRUE` for `Inf`.
#' @return `NULL` when the stage declares no `Inf`.
#' @noRd
design_whole_pools <- function(draw) {
  n <- draw$n
  if (is.data.frame(n)) {
    n <- n$n
  }
  whole <- n %in% Inf
  if (!is.numeric(n) || !any(whole)) {
    return(NULL)
  }
  whole
}

#' Stop with an error for a combination of stages that no execution supports
#'
#' Shared by `execute()` and every route that resolves a design without
#' drawing, so none of them accepts a design that `execute()` rejects.
#' @noRd
check_design_stage_constraints <- function(stages, call = rlang::caller_env()) {
  check_one_reserve_stage(stages, call = call)
  check_balanced_wr_stages(stages, call = call)

  balanced_stages <- which(vapply(
    stages,
    function(s) {
      is_balanced_method(s$draw_spec)
    },
    logical(1)
  ))
  if (length(balanced_stages) > 2) {
    balanced_methods <- unique(vapply(
      stages[balanced_stages],
      function(s) s$draw_spec$method,
      character(1)
    ))
    abort_samplyr(
      c(
        "At most two stages of a design can use a balanced method.",
        "x" = "Stages {balanced_stages} use {.val {balanced_methods}}.",
        "i" = "Use another method at all but two of these stages."
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  invisible(TRUE)
}

#' A balanced stage with replacement has no sampling below it
#'
#' Two hits of one unit would give independent subsamples at the stage
#' below, for which no variance form is implemented. A stage below that
#' selects every unit is the same under every hit.
#' @noRd
check_balanced_wr_stages <- function(stages, call = rlang::caller_env()) {
  for (i in seq_along(stages)) {
    if (!stages[[i]]$draw_spec$method %in% balanced_wr_methods) {
      next
    }
    below <- stages[seq_along(stages) > i]
    sampled <- !vapply(
      below,
      function(s) {
        design_takes_every_unit(s$draw_spec)
      },
      logical(1)
    )
    if (any(sampled)) {
      abort_samplyr(
        c(
          "Stage {i} is drawn with {.val {stages[[i]]$draw_spec$method}}, and
           a stage below it is sampled.",
          "x" = "A unit can be hit several times, and samplyr has no
                 variance form for separate subsamples of one unit.",
          "i" = "Use the method at the last stage, or above stages that
                 select every unit with {.code draw(frac = 1)}. Above sampled
                 stages, use {.val pps_chromy} for minimum replacement, or a
                 method with replacement such as {.val pps_multinomial}."
        ),
        class = "samplyr_error_draw_method_argument",
        call = call
      )
    }
  }
  invisible(NULL)
}
