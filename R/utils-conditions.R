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

#' What refuses, approximates or risks an export, stated once
#'
#' A rule returns NULL or a problem. The export raises the first refusal
#' with `abort_problem()`, and `variance_estimators()` reads the same
#' problem as a finding, showing `note` in its table. `message` is
#' interpolated in `envir`, the rule's own frame.
#' @param effect "refused", "approximate" or "risk".
#' @param decided_by "design", "frame" or "sample".
#' @noRd
problem <- function(
  class,
  message,
  note,
  effect = "refused",
  stage = NA_integer_,
  phase = NA_integer_,
  decided_by = "design",
  envir = parent.frame()
) {
  list(
    class = class,
    message = message,
    note = note,
    effect = effect,
    stage = stage,
    phase = phase,
    decided_by = decided_by,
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
#' since the function where the defect surfaces means nothing to a user.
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

#' Evaluate `expr`, giving an error it raises a samplyr class
#'
#' For `rlang::arg_match()`, whose refusal has no class of its own.
#' @noRd
with_error_class <- function(expr, class) {
  tryCatch(expr, error = function(e) {
    class(e) <- unique(c(class, "samplyr_error", class(e)))
    stop(e)
  })
}

#' Text cli prints as it stands
#'
#' Frame values such as stratum labels can hold braces, which cli reads as
#' code to evaluate when the text is placed in a message.
#' @noRd
cli_literal <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

#' Read a refusal as "cannot tell", and raise an internal error again
#'
#' For a preflight that tries a computation and falls back to a risk when
#' samplyr refuses it.
#' @noRd
null_unless_internal <- function(e) {
  if (inherits(e, "samplyr_error_internal")) {
    stop(e)
  }
  NULL
}
