#' @noRd
is_frame_stack <- function(x) {
  inherits(x, "frame_stack")
}

#' @noRd
is_frame_stack_design <- function(x) {
  inherits(x, "frame_stack_design")
}

#' The designs that rebuild a collection, without its data
#'
#' What [read_design()] returns for a frame collection file, standing to a
#' `frame_stack` as a `sampling_design` stands to a `tbl_sample`: the
#' components' designs and execution receipts, the membership mapping, the
#' key, and any declared overlaps. [replay_design()] executes each component
#' against its register and stacks the results.
#'
#' A named list and not a tibble, for the reason `frame_stack` is one: the
#' boundaries of the components and their separate receipts are kept.
#' @noRd
new_frame_stack_design <- function(designs, membership, key, overlaps = NULL) {
  structure(
    designs,
    membership = membership,
    key = key,
    overlaps = overlaps,
    class = "frame_stack_design"
  )
}

#' A key as the call that gives it: a bare column, or `c()` of several
#' @noRd
frame_key_expr <- function(key) {
  if (length(key) == 1L) {
    return(rlang::sym(key))
  }
  rlang::call2("c", !!!rlang::syms(key))
}

#' A declared overlap scale and the columns that contain it
#'
#' A value and not an expression marker, unlike `complete_links()` in
#' `share_weights()`. That marker names a column of a data frame and is
#' evaluated in its mask, whereas this one contains strings and a scale, so
#' as a value it composes in the same way as the `membership` argument.
#' @noRd
new_overlap_spec <- function(scale, args, call = caller_env()) {
  nms <- names(args) %||% rep("", length(args))
  ok <- vapply(args, is_scalar_string, logical(1))
  if (length(args) == 0L || !all(nzchar(nms)) || !all(ok)) {
    abort_samplyr(
      c(
        "Each argument in {.arg ...} must be named by its frame and give one
         column name as a string.",
        "i" = "For example, {.code declared_overlaps(frame = \"column\", ...,
               scale = \"{scale}\")}, with one argument per frame."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  if (anyDuplicated(nms) > 0) {
    abort_samplyr(
      c(
        "Each frame must be named once.",
        "x" = "{.val {unique(nms[duplicated(nms)])}} {?is/are} named more than
               once."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  cols <- vapply(args, identity, character(1))
  names(cols) <- nms
  if (anyDuplicated(unname(cols)) > 0) {
    repeated <- unique(cols[duplicated(unname(cols))])
    abort_samplyr(
      c(
        "Each frame must have a different overlap column.",
        "x" = "{.field {repeated}} {?is/are} given for more than one frame."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  structure(
    list(scale = scale, cols = cols),
    class = "samplyr_overlap_spec"
  )
}

#' @noRd
is_resolved_overlaps <- function(x) {
  inherits(x, "samplyr_resolved_overlaps")
}
