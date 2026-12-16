#' How a stage computes inclusion probabilities or expected hits from its
#' measure of size
#'
#' `"clipped"` scales sizes to the sample size and caps them at one, so the
#' expected sample size can be smaller than requested (`pps_poisson`).
#' `"calibrated"` allocates the sample size exactly, by
#' `sondage::inclusion_prob()`, so it requires as many units of positive size
#' as the sample size, whether the realized size is fixed or random. `"hits"`
#' gives expected hits with replacement, by `sondage::expected_hits()`. `NA`
#' for a stage whose values are not computed from a measure of size.
#' @noRd
mos_route <- function(draw_spec) {
  if (is_null(draw_spec$mos) || draw_spec$method %in% equal_prob_methods) {
    return(NA_character_)
  }
  if (identical(draw_spec$method, "pps_poisson")) {
    "clipped"
  } else if (is_multi_hit_method(draw_spec)) {
    "hits"
  } else {
    "calibrated"
  }
}

#' Each unit's share of a pool's total measure of size
#'
#' Every value can be finite while their sum is not, and dividing by an
#' infinite sum gives zero shares. Dividing by the largest value first
#' keeps the sum finite. Callers keep their own arithmetic when the sum is
#' finite, so ordinary results do not change in the last bits. A caller
#' that has the sum already passes it as `total`.
#' @noRd
mos_shares <- function(mos_vals, total = sum(mos_vals)) {
  if (is.finite(total)) {
    return(mos_vals / total)
  }
  scaled <- mos_vals / max(mos_vals)
  scaled / sum(scaled)
}

#' Inclusion probabilities or expected hits from a measure of size, on the
#' stage's route
#'
#' The one place a measure of size becomes inclusion probabilities or
#' expected hits, for execution, previews and ex-ante probabilities. On the
#' clipped route `frac` is the pool's rate (`n / N` when `NULL`), and
#' `n_clipped` counts the units capped at one. Every route rejects a pool
#' that `mos_shortfall()` reports, as `validate_frame()` does before
#' execution.
#' @noRd
mos_chances <- function(
  mos_vals,
  n,
  draw_spec,
  frac = NULL,
  call = caller_env()
) {
  if (!replicate_memo_active()) {
    return(pool_chances(mos_vals, n, draw_spec, frac, call))
  }
  # The same pools are read in each replicate, so a pool's values are kept.
  memo_call(
    paste0(
      "mos_chances:",
      rlang::hash(list(mos_vals, n, frac, isTRUE(draw_spec$take_all)))
    ),
    function(mos_vals, n, draw_spec, frac) {
      pool_chances(mos_vals, n, draw_spec, frac, call)
    },
    mos_vals,
    n,
    draw_spec,
    frac
  )
}

#' @noRd
pool_chances <- function(mos_vals, n, draw_spec, frac, call) {
  route <- mos_route(draw_spec)
  # A stratum whose `n` is `Inf` is a take-all stratum, regardless of sizes.
  if (pool_takes_all(draw_spec) && !identical(route, "hits")) {
    return(list(pik = rep(1, length(mos_vals)), n_clipped = 0L))
  }
  if (identical(route, "clipped")) {
    N <- length(mos_vals)
    if (N == 0L) {
      return(list(pik = numeric(), n_clipped = 0L))
    }
    rate <- frac %||% (n / N)
    refuse_mos_shortfall(mos_vals, rate * N, route, call = call)
    raw <- if (is.finite(sum(mos_vals))) {
      rate * mos_vals / sum(mos_vals) * N
    } else {
      rate * mos_shares(mos_vals) * N
    }
    return(list(pik = pmin(raw, 1), n_clipped = sum(raw > 1)))
  }
  refuse_mos_shortfall(mos_vals, n, route, call = call)
  pik <- switch(
    route,
    calibrated = sondage::inclusion_prob(mos_vals, n),
    hits = sondage::expected_hits(mos_vals, n),
    abort_internal(
      "Internal error: no route computes the first-order values of this stage."
    )
  )
  list(
    pik = whole_chances_for(pik, draw_spec$method, call = call),
    n_clipped = 0L
  )
}

#' The values used for a method's draw, those near an integer set to it
#'
#' `snap_whole_chances()` where the pool keeps its sample size. Balanced
#' draws reject a value within their `eps` of a whole number, so they stop
#' with an error where the sample size cannot be kept. The other methods then
#' use sondage's values unchanged, and the integer parts of a
#' minimum-replacement draw are read by sondage's rule (`whole_hit_parts()`).
#' @noRd
whole_chances_for <- function(pik, method, call = caller_env()) {
  snapped <- snap_whole_chances(pik)
  if (!is_null(snapped)) {
    return(snapped)
  }
  if (!method %in% c(balanced_methods, balanced_wr_methods)) {
    return(pik)
  }
  abort_samplyr(
    c(
      "The inclusion probabilities or expected numbers of hits of a pool
       that are within 1e-10 of a whole number cannot be set to that number
       while keeping the sample size of {round(sum(pik))} and positive values
       for the other units.",
      "x" = "The unadjusted values cannot be passed to the sampler of
             method {.val {method}}.",
      "i" = "A method that is not balanced, such as {.val pps_cps} without
             replacement, accepts these values."
    ),
    class = "samplyr_error_chance_rounding",
    call = call
  )
}

#' The distance to a whole number within which a value is that number
#'
#' The wider of the two rules sondage applies: the balanced draws reject a
#' fractional part within their `eps` (1e-10) of 0 or 1, and the
#' minimum-replacement draws read a value within 64 ulp of a whole number
#' as that number.
#' @noRd
whole_chance_tol <- function(x) {
  pmax(1e-10, 64 * .Machine$double.eps * abs(x))
}

#' Values near a whole number of at least one, set to that number
#'
#' A value that is a whole number in exact arithmetic is often computed a few
#' ulp away from it, which is rejected for a balanced draw and would make the
#' integer part of expected hits depend on rounding. Every value used by a draw
#' is passed through this function, so the same integer parts are read for the
#' selection and for the variance at export: a whole number, or a value farther
#' than `whole_chance_tol()` from one. A value near zero is unchanged, because
#' rounding it would exclude the unit.
#'
#' `x` contains one pool's values. The values not set to a whole number are
#' scaled to absorb the change of the others, so the pool keeps its total,
#' which a fixed-size draw requires to equal its sample size. They remain
#' proportional to size, as sondage allocates the sample size left after its
#' certainty units, regardless of how far that moves them. A scaled value can
#' in turn come near a whole number, so the step is repeated until no value
#' does. Inclusion probabilities are only moved up to one, so the others are
#' only moved down. `NULL` when the total cannot be kept: no sample size is
#' left for the other units, or one of them would come within rounding of
#' zero.
#' @noRd
snap_whole_chances <- function(x) {
  whole <- rep(FALSE, length(x))
  repeat {
    nearest <- round(x)
    close <- !whole & nearest >= 1 & abs(x - nearest) <= whole_chance_tol(x)
    if (!any(close)) {
      return(x)
    }
    # Exact differences, so the shift does not depend on how sum() rounds.
    shift <- sum(x[close] - nearest[close])
    x[close] <- nearest[close]
    whole <- whole | close
    if (shift == 0) {
      next
    }
    rest <- !whole & x > 0
    if (!any(rest)) {
      if (abs(shift) > whole_chance_tol(sum(x))) {
        return(NULL)
      }
      next
    }
    factor <- 1 + shift / sum(x[rest])
    scaled <- x[rest] * factor
    # A positive value must stay away from zero, which no draw can select.
    if (
      factor <= 0 ||
        any(
          scaled <= whole_chance_tol(scaled) &
            x[rest] > whole_chance_tol(x[rest])
        )
    ) {
      return(NULL)
    }
    x[rest] <- scaled
  }
}

#' The integer and fractional parts of expected hits read from the weights
#'
#' sondage's rule: a value within 64 ulp of a whole number is that number,
#' and the integer part is the floor. The expected hits used by a draw are
#' whole numbers or farther from a whole number (`whole_chances_for()`), and
#' the inverse of a stage weight is within one ulp of them, so the rule
#' recovers the parts used by the sampler.
#' @noRd
whole_hit_parts <- function(prob) {
  nearest <- round(prob)
  close <- nearest >= 1 & abs(prob - nearest) <= 64 * .Machine$double.eps * prob
  prob[close] <- nearest[close]
  whole <- floor(prob)
  list(whole = whole, frac = prob - whole)
}

#' Whether a pool is a take-all pool, so that no size determines its values
#'
#' Set on the pool's draw by `resolve_stratum_draw_spec()` for a stratum
#' whose `n` is `Inf`.
#' @noRd
pool_takes_all <- function(draw_spec) {
  isTRUE(draw_spec$take_all)
}

#' Why a pool cannot take `n` by size on `route`, or `NA`
#'
#' `"zero"` when no size is left to draw from. `"short"` when the
#' calibrated route must spread `n` over fewer units of positive size, since
#' a unit of size zero is never selected.
#' @noRd
mos_shortfall <- function(mos_vals, n, route) {
  if (n > 0 && sum(mos_vals) <= 0) {
    "zero"
  } else if (identical(route, "calibrated") && n > sum(mos_vals > 0)) {
    "short"
  } else {
    NA_character_
  }
}

#' @noRd
refuse_mos_shortfall <- function(mos_vals, n, route, call = caller_env()) {
  switch(
    mos_shortfall(mos_vals, n, route),
    zero = abort_samplyr(
      c(
        "PPS sampling requires a pool with at least one unit of positive
         measure of size.",
        "x" = "The measures of size of a pool sum to zero."
      ),
      class = "samplyr_error_mos_zero_sum",
      call = call
    ),
    short = abort_samplyr(
      c(
        "A draw of {format(n)} {cli::qty(n)}unit{?s} by size requires at
         least as many units with a positive measure of size.",
        "x" = "The pool has {sum(mos_vals > 0)} such unit{?s}. A unit of size
               zero is never selected.",
        "i" = "{.fn validate_frame} names the pools."
      ),
      class = "samplyr_error_mos_too_few_positive",
      call = call
    )
  )
  invisible(NULL)
}
