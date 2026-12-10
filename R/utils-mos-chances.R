#' How a stage turns its measure of size into chances
#'
#' `"clipped"` scales sizes to the take and caps them at one, so the
#' expected size can fall short (`pps_poisson`). `"calibrated"` spreads the
#' take exactly, by `sondage::inclusion_prob()`, so it needs as many units
#' of positive size as the take, whether the realized size is fixed or
#' random. `"hits"` gives expected hits with replacement, by
#' `sondage::expected_hits()`. `NA` for a stage whose chances do not come
#' from a measure of size.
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

#' Chances from a measure of size, on the stage's route
#'
#' The one place a measure of size becomes inclusion probabilities or
#' expected hits, for execution, previews and ex-ante probabilities. On the
#' clipped route `frac` is the pool's rate (`n / N` when `NULL`), and
#' `n_clipped` counts the units capped at one. Every route refuses a pool
#' `mos_shortfall()` finds, as `validate_frame()` does ahead of time.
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
  # Each replicate reads the same pools, so a pool's chances are kept.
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
  # A stratum whose `n` is `Inf` is taken whole, whatever its sizes.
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
      "Internal error: no measure of size sets this stage's chances."
    )
  )
  list(
    pik = whole_chances_for(pik, draw_spec$method, call = call),
    n_clipped = 0L
  )
}

#' The chances a method draws with, near-whole ones set whole
#'
#' `snap_whole_chances()` where the pool keeps its take. Balanced draws
#' refuse a chance within their `eps` of a whole number, so they are
#' refused where it cannot. The other methods then take sondage's chances
#' as they are, and a minimum-replacement draw reads their whole parts by
#' sondage's own rule (`whole_hit_parts()`).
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
      "Cannot draw a pool by {.val {method}} with chances this close to whole
       numbers.",
      "x" = "The draw refuses a chance within 1e-10 of a whole number, and
             setting those chances whole would leave the pool unable to keep
             its take of {round(sum(pik))}.",
      "i" = "A method that is not balanced, such as {.val pps_cps}, takes
             these chances as they are."
    ),
    class = "samplyr_error_chance_rounding",
    call = call
  )
}

#' The distance to a whole number within which a chance is that number
#'
#' The wider of the two rules sondage applies: the balanced draws refuse a
#' fractional part within their `eps` (1e-10) of 0 or 1, and the
#' minimum-replacement draws read a value within 64 ulp of a whole number
#' as that number.
#' @noRd
whole_chance_tol <- function(x) {
  pmax(1e-10, 64 * .Machine$double.eps * abs(x))
}

#' Chances near a whole number of at least one, set to that number
#'
#' A chance that is whole in exact arithmetic often comes out a few ulp
#' away, which a balanced draw refuses and which would leave the whole part
#' of expected hits to rounding. Every chance a draw takes passes here, so
#' the sampler and the variance export read the same whole parts: a whole
#' number, or a value farther than `whole_chance_tol()` from one. A chance
#' near zero is left alone, since rounding it would exclude the unit.
#'
#' `x` holds one pool's chances. The chances not set to a whole number are
#' scaled to take up what the others moved, so the pool keeps its total,
#' which a fixed-size draw requires to be its take. They stay proportional to size, as sondage spreads the
#' take left after its certainty units, however far that moves them. A
#' scaled chance can come within reach of a whole number in turn, so the
#' step repeats until none does. Inclusion probabilities only move up to
#' one, so the others only move down. `NULL` when the total cannot be
#' kept: no take is left for the other units, or one of them would come
#' within rounding of zero.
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
    # A positive chance must stay clear of zero, which no draw can take.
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

#' The whole and fractional parts of expected hits read from the weights
#'
#' sondage's rule: a value within 64 ulp of a whole number is that number,
#' and the whole part is the floor. The expected hits a draw took are whole
#' or farther from a whole number (`whole_chances_for()`), and the inverse
#' of a stage weight is within one ulp of them, so the rule recovers the
#' parts the sampler booked.
#' @noRd
whole_hit_parts <- function(prob) {
  nearest <- round(prob)
  close <- nearest >= 1 & abs(prob - nearest) <= 64 * .Machine$double.eps * prob
  prob[close] <- nearest[close]
  whole <- floor(prob)
  list(whole = whole, frac = prob - whole)
}

#' Whether a pool is taken whole, so that no size sets its chances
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
        "Cannot use PPS sampling: sum of MOS values is zero.",
        "i" = "At least one unit must have a positive measure of size."
      ),
      class = "samplyr_error_mos_zero_sum",
      call = call
    ),
    short = abort_samplyr(
      c(
        "Cannot draw {format(n)} {cli::qty(n)}unit{?s} by size from
         {sum(mos_vals > 0)} unit{?s} with a positive measure of size.",
        "i" = "A unit of size zero is never selected, so a pool needs at
               least as many units of positive size as its take.",
        "i" = "{.fn validate_frame} names the pools."
      ),
      class = "samplyr_error_mos_positive_short",
      call = call
    )
  )
  invisible(NULL)
}
