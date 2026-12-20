#' Find the reserved argument a stray name in `...` was most likely meant to be
#' @noRd
suggest_reserved_arg <- function(
  name,
  candidates,
  max_dist = 2L,
  prefix = FALSE
) {
  if (!is_character(name) || length(name) != 1L || !nzchar(name)) {
    return(NULL)
  }
  if (length(candidates) == 0L) {
    return(NULL)
  }
  distances <- as.integer(utils::adist(name, candidates, ignore.case = TRUE))
  # Of short names, one edit in three letters is a near miss, or a swap.
  bound <- pmin(max_dist, (pmax(nchar(name), nchar(candidates)) - 1L) %/% 2L)
  letters_of <- function(x) sort(strsplit(tolower(x), "", fixed = TRUE)[[1]])
  swapped <- vapply(
    candidates,
    function(cand) identical(letters_of(cand), letters_of(name)),
    logical(1)
  )
  near <- distances <= bound | (swapped & distances <= max_dist)
  if (any(near)) {
    return(candidates[[which(near)[which.min(distances[near])]]])
  }
  if (!prefix) {
    return(NULL)
  }
  # Suggest expansions only after an argument is known to be invalid.
  starts <- vapply(
    candidates,
    function(cand) startsWith(tolower(name), tolower(cand)),
    logical(1)
  )
  if (!any(starts)) {
    return(NULL)
  }
  matches <- candidates[starts]
  matches[[which.max(nchar(matches))]]
}

#' Message bullets naming a stray argument and its likely intended spelling
#'
#' Formatted here, not returned as cli templates, because the caller raises
#' them from a frame where these locals no longer exist.
#' @noRd
stray_arg_bullets <- function(name, candidates) {
  suggestion <- suggest_reserved_arg(name, candidates)
  advice <- if (!is.null(suggestion)) {
    cli::format_inline("Did you mean {.arg {suggestion}}?")
  } else if (length(candidates) == 1L) {
    cli::format_inline("The only named argument here is {.arg {candidates}}.")
  } else {
    cli::format_inline(
      "Named arguments here must be one of {.arg {candidates}}."
    )
  }
  c(
    "x" = cli_literal(cli::format_inline(
      "{.arg {name}} is not an argument of this function."
    )),
    "i" = advice
  )
}

#' Stop with an error for any argument passed in an unused `...`
#'
#' @param dots The caller's `...` as quosures from `enquos()`. Forcing them
#'   would evaluate a stray expression first, with its own error message.
#' @param candidates The arguments that follow `...`, for suggestions.
#' @param elsewhere Arguments of another verb, named by the argument, valued
#'   by the verb, that a user may pass here by mistake.
#' @noRd
check_keyword_args <- function(
  dots,
  candidates,
  elsewhere = character(0),
  call = rlang::caller_env()
) {
  if (length(dots) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(dots) %||% rep("", length(dots))

  named <- which(nzchar(nms))
  if (length(named) > 0) {
    name <- nms[[named[[1]]]]
    bullets <- stray_arg_bullets(name, candidates)
    if (name %in% names(elsewhere)) {
      bullets[["i"]] <- cli::format_inline(
        "{.arg {name}} is an argument of {.fn {elsewhere[[name]]}}."
      )
    }
    abort_samplyr(
      c("This function does not accept one of the arguments given.", bullets),
      class = "samplyr_error_unknown_argument",
      call = call
    )
  }

  abort_samplyr(
    c(
      "{length(dots)} argument{?s} {?was/were} passed positionally where only
       named arguments are accepted.",
      "i" = "{.arg {candidates}} follow{?s/} {.code ...}, so each must be
             given by name."
    ),
    class = "samplyr_error_unnamed_argument",
    call = call
  )
}

#' Stop with an error for unknown names in a `...` that is forwarded
#'
#' Checks against an explicit list of accepted names, so no downstream
#' argument is forced only to test whether it was used.
#' @noRd
check_forwarded_args <- function(
  dots,
  owned,
  accepted,
  derived = character(0),
  forwarded_to,
  call = rlang::caller_env()
) {
  if (length(dots) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(dots) %||% rep("", length(dots))

  unnamed <- sum(!nzchar(nms))
  if (unnamed > 0) {
    abort_samplyr(
      c(
        "The arguments in {.code ...} must be named.",
        "x" = "{unnamed} argument{?s} {?was/were} given by position.",
        "i" = "{.code ...} is passed to {.fn {forwarded_to}}, where a value
               given by position is matched to the first argument still
               free.",
        "i" = "Give every argument after the sample by name."
      ),
      class = "samplyr_error_unnamed_argument",
      call = call
    )
  }

  known <- c(owned, accepted)
  stray <- setdiff(nms, known)
  if (length(stray) == 0L) {
    return(invisible(NULL))
  }

  if ("calibrate.formula" %in% stray) {
    abort_samplyr(
      c(
        "{.arg calibrate.formula} cannot be given in {.code ...}.",
        "x" = "It declares that the sampling weights have already been
               calibrated, and {.field .weight} contains design weights.",
        "i" = "Export the sample first, then use {.fn survey::calibrate} with
               the known population totals."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }

  if (stray[[1]] %in% derived) {
    abort_samplyr(
      c(
        "{.arg {stray[[1]]}} cannot be given in {.code ...}.",
        "i" = "samplyr derives {.arg {stray[[1]]}} from the executed sample
               and its design."
      ),
      class = "samplyr_error_derived_argument",
      call = call,
      argument = stray[[1]]
    )
  }

  # Let known names win suggestion distance ties.
  suggestion <- suggest_reserved_arg(stray[[1]], c(known, derived))
  advice <- if (!is_null(suggestion) && suggestion %in% derived) {
    cli::format_inline(
      "Did you mean {.arg {suggestion}}? samplyr derives it from the executed
       sample and its design, so it cannot be given here either."
    )
  } else if (!is_null(suggestion)) {
    cli::format_inline("Did you mean {.arg {suggestion}}?")
  } else {
    cli::format_inline(
      "{.code ...} is passed to {.fn {forwarded_to}}, and the arguments of
       this function are {.arg {owned}}."
    )
  }
  abort_samplyr(
    c(
      "This function does not accept one of the arguments given.",
      "x" = cli_literal(cli::format_inline(
        "{.arg {stray[[1]]}} is not an argument of this function or of
         {.fn {forwarded_to}}."
      )),
      "i" = advice
    ),
    class = "samplyr_error_unknown_argument",
    call = call
  )
}
