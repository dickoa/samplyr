#' @noRd
abort_samplyr <- function(
  message,
  class = NULL,
  call = rlang::caller_env(),
  envir = parent.frame(),
  ...
) {
  cli_abort(
    message,
    ...,
    class = c(class, "samplyr_error"),
    call = call,
    .envir = envir
  )
}

#' Raise a samplyr warning or message
#'
#' Like `abort_samplyr()`, the class is required and a parent class is
#' added, so a caller can handle every samplyr warning or message at once.
#' Other arguments become fields of the condition.
#' @noRd
warn_samplyr <- function(message, class, ..., envir = parent.frame()) {
  cli_warn(message, ..., class = c(class, "samplyr_warning"), .envir = envir)
}

#' @noRd
inform_samplyr <- function(message, class, ..., envir = parent.frame()) {
  cli_inform(message, ..., class = c(class, "samplyr_message"), .envir = envir)
}

#' A condition that rejects, approximates or puts at risk an export
#'
#' A rule returns NULL or a problem. The export raises the first problem
#' with `abort_problem()`, and `variance_estimators()` reads the same
#' problem as a finding, showing `note` in its table. `message` is
#' interpolated in `envir`, the frame of the rule.
#' @param effect "unsupported", "approximate" or "risk".
#' @param determined_by "design", "frame" or "sample".
#' @noRd
problem <- function(
  class,
  message,
  note,
  effect = "unsupported",
  stage = NA_integer_,
  phase = NA_integer_,
  determined_by = "design",
  envir = parent.frame()
) {
  list(
    class = class,
    message = message,
    note = note,
    effect = effect,
    stage = stage,
    phase = phase,
    determined_by = determined_by,
    envir = envir
  )
}

#' @noRd
abort_problem <- function(problem, call = rlang::caller_env()) {
  abort_samplyr(
    problem$message,
    class = problem$class,
    call = call,
    envir = problem$envir
  )
}

#' @noRd
warn_problem <- function(problem, call = rlang::caller_env()) {
  warn_samplyr(
    problem$message,
    class = problem$class,
    call = call,
    envir = problem$envir
  )
}

#' Raise an error that only a defect in samplyr can reach
#'
#' The class is `samplyr_error_internal`. No call is shown by default,
#' since the internal function where the defect appears is of no use to a
#' user.
#' @noRd
abort_internal <- function(message, call = NULL, envir = parent.frame(), ...) {
  abort_samplyr(
    message,
    class = "samplyr_error_internal",
    call = call,
    envir = envir,
    ...
  )
}

#' Evaluate `expr` and add a samplyr class to an error it raises
#'
#' For `rlang::arg_match()`, whose error has no samplyr class.
#' @noRd
with_error_class <- function(expr, class) {
  tryCatch(expr, error = function(e) {
    class(e) <- unique(c(class, "samplyr_error", class(e)))
    stop(e)
  })
}

#' Text that cli prints unchanged
#'
#' Frame values such as stratum labels can contain braces, which cli reads as
#' code to evaluate when the text is placed in a message.
#' @noRd
cli_literal <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

#' Return NULL for a samplyr error, and raise an internal error again
#'
#' For a preflight that tries a computation and reports a risk when samplyr
#' stops with an error, because the outcome cannot be determined.
#' @noRd
null_unless_internal <- function(e) {
  if (inherits(e, "samplyr_error_internal")) {
    stop(e)
  }
  NULL
}
