#' Design effect and effective sample size
#'
#' These are the \pkg{svyplan} generics re-exported by samplyr. Samplyr adds
#' `tbl_sample` methods rather than defining competing generics.
#'
#' The `tbl_sample` methods report the **weighting loss**: how much precision
#' the realized weights cost relative to a self-weighting sample of the same
#' size. This is Kish's design effect,
#' \eqn{n \sum w_i^2 / (\sum w_i)^2}{n * sum(w^2) / sum(w)^2}, computed from
#' the `.weight` column, so it equals 1 for a self-weighting design and rises
#' with weight variability. It is outcome-independent, which is what makes it
#' available from the sample alone.
#'
#' It is one component of a full design effect and not a substitute for one.
#' Clustering and stratification also move precision, and neither is visible in
#' the weights. To estimate a design effect that reflects them, fit the design
#' and ask the estimator: `as_svydesign()` then `survey::svymean(deff = TRUE)`,
#' which is outcome-specific by necessity. To *anticipate* the clustering
#' component before collecting data, name the planning arguments in the same
#' call: `design_effect(x, icc = , take = )` forwards them to
#' [svyplan::design_effect()] and returns the weighting loss multiplied by the
#' anticipated clustering component. Positional arguments are refused, since
#' these methods take no outcome variable. A sample whose reserve is not settled
#' is refused, since its weights describe the whole list, and so is a sample
#' with stages still to draw, since its final weights depend on them.
#'
#' @param x A `tbl_sample`, or a numeric weight vector passed to the svyplan
#'   method.
#' @param ... Passed to the svyplan method: the planning arguments `icc`,
#'   `take` and `var_ratio` are the useful ones here. For a design of more
#'   than two stages, `icc` and `take` hold one value per stage below the
#'   first. Every argument must be named. svyplan reports any name it does
#'   not recognize.
#'
#' @return `design_effect()` returns a numeric `svyplan_deff` object. Use
#'   [as.double()] for the value. `effective_n()` returns a numeric scalar.
#'
#' @examples
#' set.seed(1207)
#' frame <- data.frame(
#'   id = 1:200,
#'   stratum = rep(c("A", "B"), each = 100),
#'   income = c(rnorm(100, 50, 10), rnorm(100, 80, 15))
#' )
#'
#' # A disproportionate allocation costs precision through its weights
#' samp <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = c(A = 10, B = 40)) |>
#'   execute(frame, seed = 1213)
#'
#' design_effect(samp)
#' effective_n(samp)
#'
#' # A proportional allocation is self-weighting, so the loss is 1
#' prop_samp <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = c(A = 25, B = 25)) |>
#'   execute(frame, seed = 1213)
#'
#' design_effect(prop_samp)
#'
#' # Anticipating the clustering component: the weighting loss above,
#' # multiplied by the clustering component the planning arguments imply
#' design_effect(samp, icc = 0.05, take = 25)
#'
#' @references
#' Kish, L. (1965). *Survey Sampling*. Wiley.
#'
#' @seealso [svyplan::design_effect()], [svyplan::effective_n()],
#'   [svyplan::varcomp()], [svyplan::n_cluster()],
#'   [as_svydesign()] to hand the design to \pkg{survey} for an
#'   outcome-specific design effect
#'
#' @family diagnostics
#' @name design_effect
#' @importFrom svyplan design_effect effective_n
#' @export
svyplan::design_effect

#' @rdname design_effect
#' @export
svyplan::effective_n

#' @rdname design_effect
#' @export
design_effect.tbl_sample <- function(x, ...) {
  check_weighting_deff_dots(enquos(...), "design_effect")
  design_effect(weights = sample_weights(x, "design_effect"), ...)
}

#' @rdname design_effect
#' @export
effective_n.tbl_sample <- function(x, ...) {
  check_weighting_deff_dots(enquos(...), "effective_n")
  effective_n(weights = sample_weights(x, "effective_n"), ...)
}

#' Refuse a positional argument to the weighting-loss verbs
#'
#' `design_effect(x, y)` is the natural first thing to try, and it reads as
#' "the design effect for `y`". These methods take no outcome: the weighting
#' loss is computed from `.weight` alone, which is what makes it available
#' without one. Unguarded, the outcome is forwarded to svyplan and forced
#' there, so the user is told `object 'y' not found`.
#'
#' Only positional values are refused. Named arguments legitimately forward
#' to svyplan's planning components, and svyplan rejects the names it does
#' not know, so re-checking them here would duplicate a check that already
#' exists and would have to track svyplan's releases.
#'
#' @param dots The caller's `...`, captured with `enquos()`. The names are
#'   read without forcing the values.
#' @noRd
check_weighting_deff_dots <- function(dots, fn, call = rlang::caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))
  unnamed <- sum(!nzchar(nms))
  if (unnamed == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn}} takes no outcome variable.",
      "x" = "{unnamed} argument{?s} {?was/were} passed positionally.",
      "i" = "It reports the weighting (Kish) design effect, computed from
             the {.field .weight} column alone.",
      "i" = "For an outcome-specific design effect, export the sample with
             {.fn as_svydesign} and use
             {.code survey::svymean(deff = TRUE)}.",
      "i" = "To add an anticipated clustering component, name the planning
             arguments: {.code {fn}(x, icc = , take = )}."
    ),
    class = "samplyr_error_unnamed_argument",
    call = call
  )
}

#' The stages of a sample's design it has not drawn yet
#' @noRd
stages_to_draw <- function(x) {
  setdiff(seq_along(get_design(x)$stages), get_stages_executed(x))
}

#' Refuse a sample with no rows before a calculation on its rows
#' @noRd
check_sample_has_rows <- function(x, fn, call = caller_env()) {
  if (nrow(x) > 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn}} needs a sample with rows.",
      "x" = "This sample has no rows, as when every unit selected above the
             last stage has none below it, or a random-size draw is empty."
    ),
    class = "samplyr_error_survey_empty_sample",
    call = call
  )
}

#' Extract the weight column a weighting-loss calculation needs
#' @noRd
sample_weights <- function(x, fn, call = caller_env()) {
  rlang::local_error_call(call)
  check_single_replicate(x, fn)
  check_sample_unmodified(x, fn)
  check_reserve_settled(x, fn, action = "measure the weighting loss of")
  pending <- stages_to_draw(x)
  if (length(pending) > 0L) {
    still <- if (length(pending) == 1L) {
      paste(
        "Stage",
        pending,
        "is still to draw, and the final weights depend
        on it."
      )
    } else {
      paste(
        "Stages",
        paste(pending, collapse = ", "),
        "are still to draw,
        and the final weights depend on them."
      )
    }
    abort_samplyr(
      c(
        "{.fn {fn}} needs every stage of the design drawn.",
        "x" = still,
        "i" = "Continue the sample with {.fn execute} first. {.fn summary}
               gives the coefficient of variation of the weights so far."
      ),
      class = "samplyr_error_sample_incomplete"
    )
  }
  check_sample_has_rows(x, fn)
  w <- x[[".weight"]]
  if (is.null(w)) {
    abort_samplyr(
      "tbl_sample has no {.field .weight} column.",
      class = "samplyr_error_tbl_sample_missing_attributes"
    )
  }
  w
}
