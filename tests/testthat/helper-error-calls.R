## Calls of the classed errors the suite catches

# Every classed error caught by expect_error() is recorded here, and
# test-zzz-error-calls.R checks that each one raised through an exported
# function names that function, or no call, rather than an internal helper.
error_calls <- new.env(parent = emptyenv())
error_calls$rows <- list()

record_error_call <- function(cnd) {
  if (!inherits(cnd, "samplyr_error")) {
    return(invisible(NULL))
  }
  trace <- cnd$trace
  entry <- NA_character_
  path <- NA_character_
  if (!is.null(trace) && nrow(trace) > 0L) {
    own <- which(trace$namespace %in% "samplyr")
    if (length(own) > 0L) {
      fns <- vapply(
        trace$call[own],
        function(cl) paste(deparse(cl[[1L]]), collapse = "")[1L],
        ""
      )
      entry <- fns[1L]
      # The frames that lead to the refusal, for the report.
      path <- paste(
        utils::tail(unique(fns[!grepl("abort", fns)]), 4L),
        collapse = " > "
      )
    }
  }
  call <- conditionCall(cnd)
  fn <- if (is.call(call)) call[[1L]]
  # A namespaced call names its function last.
  if (is.call(fn) && identical(fn[[1L]], quote(`::`))) {
    fn <- fn[[3L]]
  }
  head <- if (is.symbol(fn)) as.character(fn) else NA_character_
  error_calls$rows[[length(error_calls$rows) + 1L]] <- data.frame(
    class = class(cnd)[1L],
    entry = entry,
    head = head,
    path = path
  )
  invisible(NULL)
}

expect_error <- function(object, ...) {
  cnd <- testthat::expect_error(object, ...)
  if (inherits(cnd, "condition")) {
    record_error_call(cnd)
  }
  invisible(cnd)
}
