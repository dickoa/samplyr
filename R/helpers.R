#' Controlled count bounds for balanced sampling
#'
#' `bound()` is a declarative marker used inside the `aux` argument of
#' [draw()] with `method = "cube"`. It requests adjacent-integer bounds on
#' the realized sample count for every observed category of `x`.
#'
#' @param x A single categorical frame variable. Use separate `bound()` calls
#'   for separate marginal constraints.
#'
#' @return `bound()` is only meaningful inside `draw(aux = ...)` and otherwise
#'   throws an informative error.
#'
#' @examples
#' sampling_design() |>
#'   draw(
#'     n = 100,
#'     method = "cube",
#'     aux = c(income, bound(region), bound(urban_rural))
#'   )
#'
#' @family helpers
#' @export
bound <- function(x) {
  abort_marker_misused("bound", "draw(aux = ...)")
}

#' Namespaces a declarative marker may be written under
#'
#' A marker is read as an expression and never evaluated, so the qualified
#' spelling `samplyr::bound()` is matched explicitly. Only the samplyr
#' namespace is accepted, because a marker is an argument value of a samplyr
#' function.
#'
#' `control_expr_serializable()` keeps `ns = ""`, because it reads
#' expressions from a design file, where a qualified call could name any
#' package. A marker is an expression typed by the user in a session.
#' @noRd
marker_namespaces <- c("", "samplyr")

#' Stop with an error for a marker called outside its argument
#'
#' One class for the four markers. A marker is never evaluated in its
#' argument, so a call that evaluates the body is always the same mistake.
#' @noRd
abort_marker_misused <- function(fn, inside, call = caller_env()) {
  inside <- cli::cli_vec(inside, style = list("vec-sep2" = " or "))
  abort_samplyr(
    c(
      "{.fn {fn}} is a declarative marker and must be used inside
       {.code {inside}}.",
      "i" = "The function that receives the argument reads the expression
             and does not evaluate it, so a call outside that argument has no
             meaning."
    ),
    class = "samplyr_error_marker_misused",
    call = call
  )
}
