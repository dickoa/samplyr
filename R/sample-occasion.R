#' @noRd
occasion_draws <- function(x) {
  attr(x, "metadata")$per_occasion_draws %||% list()
}

#' @noRd
occasion_draws_drawn <- function(draws) {
  vapply(draws, function(d) as.integer(d$occasion), integer(1))
}

#' The occasion record of a materialized sample, or `NULL` for any other
#' @noRd
sample_occasion <- function(x) {
  attr(x, "metadata")[["occasion"]]
}

#' Does this sample pool several occasions?
#' @noRd
is_occasion_window <- function(x) {
  length(sample_occasion(x)$occasion) > 1L
}

#' The occasions of a materialized sample, named for a message
#' @noRd
sample_occasion_phrase <- function(x) {
  # A rotation program's part is numbered by the program, not by its own
  # schedule, so it is named from the program's period and subround.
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

#' Refuse a provisional occasion where its first phase would be read
#' @noRd
check_occasion_not_provisional <- function(x, fn_name, call = caller_env()) {
  occasion <- sample_occasion(x)
  if (!isTRUE(occasion$provisional)) {
    return(invisible(NULL))
  }
  # A master whose panels open several cohorts keeps drawing, so it never
  # closes, even once its schedule is drawn.
  cohorts <- schedule_has_cohorts(sample_panel_record(x)$schedule)
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not take {sample_occasion_phrase(x)} of a master whose later stages are drawn one occasion
       at a time.",
      "x" = if (cohorts) {
        "The master's panels open several cohorts, so its later stages are
         drawn one cohort at a time and the master is never complete."
      } else {
        "Some of the master's later stages are not drawn yet."
      },
      "i" = "The weights of this occasion are exact, and {.fn as_svydesign} and
             {.fn as_svrepdesign} export it by ultimate clusters from its own
             rows."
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

#' The panel assignment record a sample carries, or `NULL` when it has none
#' @noRd
sample_panel_record <- function(x) {
  attr(x, "metadata")$panel_assignment
}
