#' @noRd
occasion_draws <- function(x) {
  attr(x, "metadata")$per_occasion_draws %||% list()
}

#' @noRd
occasion_draws_drawn <- function(draws) {
  vapply(draws, function(d) as.integer(d$occasion), integer(1))
}

#' The occasion record of an occasion returned by `execute()`, or `NULL`
#' @noRd
sample_occasion <- function(x) {
  attr(x, "metadata")[["occasion"]]
}

#' Does this sample pool several occasions?
#' @noRd
is_occasion_window <- function(x) {
  length(sample_occasion(x)$occasion) > 1L
}

#' The occasions of an occasion returned by `execute()`, for a message
#' @noRd
sample_occasion_phrase <- function(x) {
  # A part of a rotation program is numbered by the program and not by its
  # schedule, so it is named from the period and subround of the program.
  occasion <- sample_occasion(x)
  if (!is_null(occasion$selection)) {
    n_subrounds <- max(1L, as.integer(occasion$n_subrounds))
    pairs <- data.frame(
      period = rep(seq_len(occasion$period), each = n_subrounds),
      subround = rep(seq_len(n_subrounds), times = occasion$period)
    )
    return(pair_phrase(
      pairs,
      (occasion$period - 1L) * n_subrounds + occasion$subround
    ))
  }
  occasion_phrase(occasion$occasion, sample_panel_record(x)$schedule)
}

#' Stop with an error for a provisional occasion where its first phase is read
#' @noRd
check_occasion_not_provisional <- function(x, fn_name, call = caller_env()) {
  occasion <- sample_occasion(x)
  if (!isTRUE(occasion$provisional)) {
    return(invisible(NULL))
  }
  # A master whose panels open several cohorts is drawn at each cohort, so it
  # is never complete, even when its schedule is drawn.
  cohorts <- schedule_has_cohorts(sample_panel_record(x)$schedule)
  abort_samplyr(
    c(
      "{.fn {fn_name}} requires a complete master for
       {sample_occasion_phrase(x)}, and the later stages of this master are
       drawn one occasion at a time.",
      "x" = if (cohorts) {
        "The panels of the master open several cohorts, so its later stages
         are drawn one cohort at a time and the master is never complete."
      } else {
        "Some later stages of the master are not drawn yet."
      },
      "i" = "The weights of this occasion are exact, and {.fn as_svydesign} and
             {.fn as_svrepdesign} export it by ultimate clusters from the rows
             of the occasion."
    ),
    class = "samplyr_error_occasion_provisional",
    call = call
  )
}

#' Name occasions in a message by their period and subround
#'
#' @param occasions Occasion numbers of `schedule`.
#' @param schedule A normalized grid, as a record stores it.
#' @param upper Capitalize the phrase, to open a sentence.
#' @noRd
occasion_phrase <- function(occasions, schedule, upper = FALSE) {
  phrase <- pair_phrase(grid_pairs(schedule), occasions)
  if (upper) {
    substr(phrase, 1L, 1L) <- toupper(substr(phrase, 1L, 1L))
  }
  phrase
}

#' The panel assignment record of a sample, or `NULL` when it has none
#' @noRd
sample_panel_record <- function(x) {
  attr(x, "metadata")$panel_assignment
}
