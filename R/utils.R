#' @noRd
equal_prob_methods <- c("srswor", "srswr", "systematic", "bernoulli")
wr_methods <- c("srswr", "pps_multinomial")
# The variance families a registered method may declare that this version
# reads. sondage may know more, and a family outside this set is refused.
known_variance_families <- c(
  "srs",
  "pps_brewer",
  "poisson",
  "wr",
  "unsupported",
  "systematic",
  "balanced",
  "spatial",
  "pmr"
)
pmr_methods <- c("pps_chromy", "pps_systematic_mr")
# Balanced with replacement: a unit takes the whole part of its expected
# hits, and the hits beyond it are balanced and can exceed one.
balanced_wr_methods <- "cube_wr"
multi_hit_methods <- c(wr_methods, pmr_methods, balanced_wr_methods)
# Hits that depend on one another, which every export but the generalized
# replicates reads as drawn with replacement.
dependent_hit_methods <- c(pmr_methods, balanced_wr_methods)
pps_wor_methods <- c(
  "pps_brewer",
  "pps_systematic",
  "pps_cps",
  "pps_sampford",
  "pps_poisson",
  "pps_sps",
  "pps_pareto"
)
pps_wr_methods <- c("pps_multinomial", "pps_chromy", "pps_systematic_mr")
pps_methods <- c(pps_wor_methods, pps_wr_methods)
# One random start walks the frame order, so pairs can have zero joint
# chance and the frame order can bias the variance approximation.
systematic_methods <- c("systematic", "pps_systematic", "pps_systematic_mr")
prn_methods <- c(
  "srswor",
  "bernoulli",
  "pps_poisson",
  "pps_sps",
  "pps_pareto",
  "scps"
)
spatial_balanced_methods <- c("lpm2", "scps")
balanced_methods <- c("cube", spatial_balanced_methods)
builtin_methods <- c(
  equal_prob_methods,
  pps_methods,
  balanced_methods,
  balanced_wr_methods
)
builtin_method_aliases <- c(balanced = "cube")
valid_builtin_methods <- c(builtin_methods, names(builtin_method_aliases))
jip_methods <- c(pps_methods, balanced_methods)

# Random-size Poisson methods require the Horvitz-Thompson Poisson variance.
rs_poisson_methods <- c("bernoulli", "pps_poisson")

# Report PPS Poisson pools below 95 percent of their reachable target.
poisson_shortfall_tolerance <- 0.95

#' Return the public family prefix for a registered method
#' @noRd
custom_method_prefix <- function(method) {
  if (grepl("^pps_.+", method)) {
    return("pps")
  }
  if (grepl("^balanced_.+", method)) {
    return("balanced")
  }
  NULL
}

#' Normalize compatibility names to their canonical public form
#' @noRd
canonical_method_name <- function(method, method_type = NULL) {
  if (identical(method, "balanced")) {
    return("cube")
  }
  if (
    is_balanced_type(method_type) &&
      grepl("^pps_.+", method)
  ) {
    return(sub("^pps_", "balanced_", method))
  }
  method
}

#' Map a samplyr method name to its sondage registry name
#' @noRd
sondage_method_name <- function(method) {
  if (method %in% c("balanced", "cube", "cube_wr")) {
    return("cube")
  }
  sub("^(pps|balanced)_", "", method)
}

#' Check if a method is a custom registered method in sondage
#' @noRd
is_custom_method <- function(method) {
  if (is_null(custom_method_prefix(method))) {
    return(FALSE)
  }
  sondage_name <- sondage_method_name(method)
  sondage::is_registered_method(sondage_name)
}

#' Query metadata for a custom registered method
#' @return A list with type, fixed_size, supports_prn, or NULL.
#' @noRd
custom_method_spec <- function(method) {
  spec <- sondage::method_spec(sondage_method_name(method))
  spec$type <- canonical_method_type(spec$type)
  spec
}

#' The type of a registered method under its current name
#'
#' sondage names the balanced type without replacement "balanced_wor" and
#' still reads "balanced". A design stores the first, and both are read.
#' @noRd
canonical_method_type <- function(type) {
  if (identical(type, "balanced")) "balanced_wor" else type
}

#' Whether a registered method's type is the balanced one
#' @noRd
is_balanced_type <- function(type) {
  identical(canonical_method_type(type), "balanced_wor")
}

#' A systematic stage, built-in or registered with that variance family
#' @noRd
is_systematic_draw <- function(draw_spec) {
  draw_spec$method %in%
    systematic_methods ||
    identical(draw_spec$method_variance, "systematic")
}

#' Refuse a declared variance family this version of samplyr does not read
#'
#' A consumer that met an unknown family would fall back to inferring the
#' variance from the method's type, which can give a wrong variance with no
#' message. The family enters a design at `draw()` and from a design file.
#' @noRd
check_variance_family <- function(family, method, call = caller_env()) {
  if (is_null(family) || family %in% known_variance_families) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Method {.val {method}} declares the variance family {.val {family}},
       which this version of samplyr does not read.",
      "i" = "samplyr reads {.val {known_variance_families}}. A newer
             samplyr may read it, or register the method with one of
             these."
    ),
    class = "samplyr_error_unknown_variance_family",
    call = call
  )
}

#' Probabilities tier of a built-in method, NULL for non-built-ins
#' @noRd
builtin_method_probabilities <- function(method) {
  if (!method %in% builtin_methods) {
    return(NULL)
  }
  sampling_method_dictionary()[[method]]$probability_quality
}

#' Fingerprint of a registered method's implementation
#'
#' Hashes the deparsed formals and body of `sample_fn` and `joint_fn`. The
#' enclosing environment is not covered. NULL for built-ins.
#' @noRd
method_implementation_hash <- function(spec) {
  if (is_null(spec$sample_fn)) {
    return(NULL)
  }
  fingerprint_fn <- function(f) {
    if (is_null(f)) {
      return(NULL)
    }
    list(deparse(formals(f)), deparse(body(f)))
  }
  rlang::hash(list(
    sample_fn = fingerprint_fn(spec$sample_fn),
    joint_fn = fingerprint_fn(spec$joint_fn)
  ))
}

#' Refuse a method whose selection probabilities are unknown
#' @noRd
abort_unknown_probabilities <- function(method, call = rlang::caller_env()) {
  abort_samplyr(
    c(
      "Method {.val {method}} declares its selection probabilities
       unknown, so design weights cannot be computed.",
      "i" = "samplyr weights samples by the inverse of their inclusion
             probability or expected hit count. A method whose true
             selection expectations are unknown cannot produce them.",
      "i" = "Declare {.code probabilities = \"exact\"} or
             {.code \"approximate\"} at registration if the method
             honors the {.arg pik} it receives, or draw with sondage
             directly for an unweighted selection."
    ),
    class = "samplyr_error_unknown_probabilities",
    call = call
  )
}

#' Check if method is WOR (built-in or registered)
#' @noRd
is_wor_method <- function(draw_spec) {
  method <- draw_spec$method
  if (!is_null(draw_spec$method_type)) {
    return(
      canonical_method_type(draw_spec$method_type) %in%
        c("wor", "balanced_wor")
    )
  }
  !(method %in% multi_hit_methods)
}

#' Check if method is a multi-hit method (built-in or registered)
#' @noRd
is_multi_hit_method <- function(draw_spec) {
  method <- draw_spec$method
  if (!is_null(draw_spec$method_type)) {
    return(draw_spec$method_type == "wr")
  }
  method %in% multi_hit_methods
}

#' Check if a method draws a random number of units
#' @noRd
is_random_size_method <- function(draw_spec) {
  draw_spec$method %in%
    rs_poisson_methods ||
    identical(draw_spec$method_fixed, FALSE)
}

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
  route <- mos_route(draw_spec)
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
    abort_samplyr(
      "Internal error: no measure of size sets this stage's chances.",
      class = "samplyr_error_internal",
      call = NULL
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

#' Check if a method belongs to the balanced family
#' @noRd
is_balanced_method <- function(draw_spec) {
  draw_spec$method %in%
    c(balanced_methods, balanced_wr_methods) ||
    is_balanced_type(draw_spec$method_type)
}

#' @noRd
is_finite_numeric <- function(x) {
  is.numeric(x) &&
    length(x) > 0 &&
    !anyNA(x) &&
    all(is.finite(x))
}

#' @noRd
is_integerish_numeric <- function(x, tol = sqrt(.Machine$double.eps)) {
  is_finite_numeric(x) &&
    all(abs(x - round(x)) <= tol)
}

#' Resolved certainty: an inclusion probability numerically equal to one
#'
#' Takes inclusion probabilities, never expected hits.
#' @noRd
is_certainty_probability <- function(p, tol = 100 * .Machine$double.eps) {
  is.finite(p) & p >= 1 - tol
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

#' Report a per-pool selection diagnostic, aggregate it later
#'
#' Leaves signal per pool. `execute()` emits one aggregated condition per stage.
#' @noRd
signal_selection_event <- function(operation, ..., stage = NA_integer_) {
  rlang::signal(
    message = "",
    class = "samplyr_condition_selection_event",
    operation = operation,
    stage = stage,
    payload = list(...)
  )
}

#' Report a fixed-size target the pool population could not supply
#'
#' `n_available` covers every pool the stage executed, not only capped ones.
#' @noRd
signal_population_cap <- function(
  pool_keys,
  n_capped,
  n_pools,
  n_requested,
  n_actual,
  n_available
) {
  signal_selection_event(
    "population_cap",
    pool_keys = pool_keys,
    n_capped = n_capped,
    n_pools = n_pools,
    n_requested = n_requested,
    n_actual = n_actual,
    n_available = n_available
  )
}

#' @noRd
signal_nominal_cap <- function(
  pool_keys,
  n_capped,
  n_pools,
  n_requested,
  n_available
) {
  signal_selection_event(
    "nominal_cap",
    pool_keys = pool_keys,
    n_capped = n_capped,
    n_pools = n_pools,
    n_requested = n_requested,
    n_available = n_available
  )
}

#' Values of pure calls reused across the replicates of one execution
#'
#' Some calls receive the same arguments in every replicate. While
#' `local_replicate_memo()` is active, each slot keeps its last arguments
#' and value, and a call whose arguments are bitwise identical returns the
#' stored value. Only calls that consume no random numbers may go through
#' `memo_call()`. The selection events a call signals are stored and
#' signaled again on each reuse. A call that signals any other condition,
#' or fails, is not stored.
#' @noRd
replicate_memo <- new.env(parent = emptyenv())

#' @noRd
local_replicate_memo <- function(frame = caller_env()) {
  previous <- replicate_memo$slots
  replicate_memo$slots <- new.env(parent = emptyenv())
  withr::defer(replicate_memo$slots <- previous, envir = frame)
  invisible(NULL)
}

#' @noRd
replicate_memo_active <- function() {
  !is_null(replicate_memo$slots)
}

#' Turn the memo off for the rest of the calling frame
#' @noRd
local_replicate_memo_paused <- function(frame = caller_env()) {
  previous <- replicate_memo$slots
  replicate_memo$slots <- NULL
  withr::defer(replicate_memo$slots <- previous, envir = frame)
  invisible(NULL)
}

#' @noRd
memo_call <- function(slot, fn, ...) {
  rlang::local_error_call(caller_env())
  slots <- replicate_memo$slots
  if (is_null(slots)) {
    return(fn(...))
  }
  args <- list(...)
  stored <- slots[[slot]]
  if (
    !is_null(stored) &&
      identical(stored$args, args, num.eq = FALSE, attrib.as.set = FALSE)
  ) {
    for (cnd in stored$events) {
      rlang::cnd_signal(cnd)
    }
    return(stored$value)
  }
  events <- list()
  storable <- TRUE
  value <- withCallingHandlers(
    fn(...),
    condition = function(cnd) {
      if (inherits(cnd, "samplyr_condition_selection_event")) {
        events[[length(events) + 1L]] <<- cnd
      } else {
        storable <<- FALSE
      }
    }
  )
  if (storable) {
    slots[[slot]] <- list(args = args, value = value, events = events)
  }
  value
}

#' Tag selection events with the replicate that produced them
#' @noRd
tag_replicate_events <- function(expr, replicate) {
  events <- list()
  result <- withCallingHandlers(
    expr,
    samplyr_condition_selection_event = function(cnd) {
      events[[length(events) + 1L]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )
  for (cnd in events) {
    rlang::signal(
      message = "",
      class = "samplyr_condition_selection_event",
      operation = cnd$operation,
      stage = cnd$stage,
      replicate = replicate,
      payload = cnd$payload
    )
  }
  result
}

#' Attach a stage to selection events raised by its leaves
#'
#' A population cap also carries the stage totals, which replace leaf sums.
#' @noRd
collect_stage_events <- function(expr, stage, draw_spec = NULL) {
  events <- list()
  result <- withCallingHandlers(
    expr,
    samplyr_condition_selection_event = function(cnd) {
      events[[length(events) + 1L]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )
  for (cnd in events) {
    payload <- cnd$payload
    if (identical(cnd$operation, "population_cap")) {
      payload$stage_totals <- result$stage_totals
    }
    rlang::signal(
      message = "",
      class = "samplyr_condition_selection_event",
      operation = cnd$operation,
      stage = stage,
      payload = payload
    )
  }
  signal_stage_exhausted(result$stage_totals, draw_spec, stage)
  result
}

#' Report a stage that took every unit, with the cause a cap cannot see
#'
#' A population cap is signalled only where a request exceeds a pool. A
#' fraction below 1, rounded up or raised to `min_n`, can empty every pool
#' without that, and so can any take below the first stage when every pool
#' holds one unit, which is how subsampling an earlier stage's units as a new
#' stage looks. A take equal to every pool's size, or a fraction of exactly 1,
#' asks for the census and is not reported. On a stage that also capped, the
#' event joins the cap's and adds only its cause.
#' @noRd
signal_stage_exhausted <- function(totals, draw_spec, stage) {
  if (
    is_null(totals) ||
      is_null(draw_spec) ||
      !is_wor_method(draw_spec) ||
      is_random_size_method(draw_spec) ||
      identical(draw_spec$certainty_overflow, "allow")
  ) {
    return(invisible(NULL))
  }
  if (
    is.na(totals$n_available) ||
      totals$n_available == 0L ||
      totals$n_actual < totals$n_available
  ) {
    return(invisible(NULL))
  }
  frac <- draw_spec$frac
  if (is.data.frame(frac)) {
    frac <- frac$frac
  }
  if (!is_null(frac) && all(frac == 1)) {
    return(invisible(NULL))
  }
  cause <- if (stage > 1L && totals$n_pools == totals$n_available) {
    "single_unit"
  } else if (!is_null(frac)) {
    if (is_null(draw_spec$min_n)) "frac" else "min_n"
  } else {
    return(invisible(NULL))
  }
  signal_selection_event(
    "population_cap",
    pool_keys = character(0),
    n_capped = 0L,
    n_pools = totals$n_pools,
    n_requested = totals$n_actual,
    n_actual = totals$n_actual,
    n_available = totals$n_available,
    stage_totals = totals,
    cause = cause,
    stage = stage
  )
}

#' Report a PPS Poisson pool that cannot reach the size it was asked for
#'
#' Measured against the reachable take, not the nominal one. `pik` includes
#' certainty units and `n_clipped` does not.
#' @noRd
check_poisson_shortfall <- function(
  pik,
  n_requested,
  n_reachable,
  n_clipped,
  pool_keys = character(0)
) {
  # Direct `pik` may omit a nominal count.
  if (is_null(n_requested) || is.na(n_reachable) || n_reachable <= 0) {
    return(invisible(NULL))
  }
  n_expected <- sum(pik)
  if (n_expected >= n_reachable * poisson_shortfall_tolerance) {
    return(invisible(NULL))
  }
  signal_selection_event(
    "poisson_shortfall",
    pool_keys = pool_keys,
    n_pools = 1L,
    n_requested = as.double(n_requested),
    n_reachable = as.double(n_reachable),
    n_expected = as.double(n_expected),
    n_clipped = as.integer(n_clipped)
  )
  invisible(NULL)
}

#' Name the parent pool an event came from
#'
#' Qualifies otherwise identical leaf-pool labels by their realized parent.
#' @noRd
qualify_pool_events <- function(expr, parent_key) {
  events <- list()
  result <- withCallingHandlers(
    expr,
    samplyr_condition_selection_event = function(cnd) {
      events[[length(events) + 1L]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )
  for (cnd in events) {
    payload <- cnd$payload
    keys <- payload$pool_keys
    # Parent identity defines stages without their own pools.
    payload$pool_keys <- if (length(keys) == 0L) {
      parent_key
    } else {
      ifelse(nzchar(keys), paste(parent_key, keys, sep = " > "), parent_key)
    }
    rlang::signal(
      message = "",
      class = "samplyr_condition_selection_event",
      operation = cnd$operation,
      stage = cnd$stage,
      replicate = cnd$replicate,
      payload = payload
    )
  }
  result
}

#' Collect every selection event of an execution and report each once
#' @noRd
report_selection_events <- function(expr, later_phase = FALSE) {
  events <- list()
  result <- withCallingHandlers(
    expr,
    samplyr_condition_selection_event = function(cnd) {
      events[[length(events) + 1L]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )

  if (length(events) == 0L) {
    return(result)
  }

  stage_of <- vapply(
    events,
    function(cnd) {
      paste(cnd$operation, cnd$stage %||% NA_integer_, sep = "|")
    },
    character(1)
  )
  # Use a token because missing replicate IDs do not compare equal.
  replicate_of <- vapply(
    events,
    function(cnd) {
      if (is_null(cnd$replicate)) "none" else as.character(cnd$replicate)
    },
    character(1)
  )

  for (key in unique(stage_of)) {
    in_stage <- stage_of == key
    group <- events[in_stage]
    first <- group[[1]]

    per_replicate <- lapply(
      unique(replicate_of[in_stage]),
      function(rep_id) {
        summarize_selection_events(group[replicate_of[in_stage] == rep_id])
      }
    )

    # Classify before merging replicate-specific exhaustion.
    outcome_of <- vapply(
      per_replicate,
      function(x) selection_event_outcome(first$operation, x),
      character(1)
    )

    for (outcome in unique(outcome_of)) {
      report_selection_outcome(
        outcome,
        first$stage,
        merge_replicate_aggregates(per_replicate[outcome_of == outcome]),
        later_phase = later_phase
      )
    }
  }

  result
}

#' The public reading of one replicate's aggregate
#' @noRd
selection_event_outcome <- function(operation, x) {
  if (identical(operation, "population_cap") && is_stage_census(x)) {
    return("census")
  }
  if (identical(operation, "population_cap")) {
    return("size_capped")
  }
  operation
}

#' @noRd
report_selection_outcome <- function(outcome, stage, x, later_phase = FALSE) {
  switch(
    outcome,
    census = warn_census(stage, x),
    size_capped = warn_size_capped(stage, x),
    nominal_cap = warn_nominal_capped(stage, x),
    poisson_shortfall = warn_poisson_shortfall(stage, x),
    singleton_pool = inform_singleton_strata(stage, x, later_phase),
    certainty_selected = inform_certainty_selected(stage, x),
    absent_strata = inform_absent_strata(stage, x),
    empty_parent = warn_empty_parents(stage, x),
    allocation_cap = inform_allocation_capped(stage, x),
    abort_samplyr(
      "Internal error: unhandled selection outcome {.val {outcome}}.",
      call = NULL,
      class = "samplyr_error_internal"
    )
  )
}

#' @noRd
summarize_selection_events <- function(group) {
  field <- function(name) {
    lapply(group, function(cnd) cnd$payload[[name]])
  }
  # Do not turn an absent realized count into zero.
  total <- function(name) {
    values <- unlist(field(name))
    if (length(values) == 0L) {
      return(NA_real_)
    }
    sum(values)
  }

  keys <- unique(unlist(field("pool_keys")))
  out <- list(
    pool_keys = keys,
    n_capped = total("n_capped"),
    n_pools = total("n_pools"),
    n_requested = total("n_requested"),
    n_actual = total("n_actual"),
    n_available = total("n_available"),
    n_reachable = total("n_reachable"),
    n_expected = total("n_expected"),
    n_clipped = total("n_clipped"),
    n_moved = total("n_moved"),
    n_singleton = total("n_singleton"),
    n_certain = total("n_certain"),
    n_empty = total("n_empty"),
    n_absent = total("n_absent"),
    alloc = unlist(field("alloc"))[1],
    cause = unlist(field("cause"))[1]
  )

  # Only capped pools signal, so add their shortfall to the selection.
  stage_totals <- Filter(Negate(is_null), field("stage_totals"))
  if (length(stage_totals) > 0L) {
    whole <- stage_totals[[1]]
    shortfall <- out$n_requested - out$n_actual
    out$n_pools <- whole$n_pools
    out$n_available <- whole$n_available
    out$n_actual <- whole$n_actual
    out$n_requested <- whole$n_actual + shortfall
  }
  out
}

#' Collapse one stage's per-replicate aggregates into the single report
#'
#' Counts come from the first replicate and pool keys are unioned. `varied`
#' flags that the two came apart.
#' @noRd
merge_replicate_aggregates <- function(per_replicate) {
  out <- per_replicate[[1]]
  out$n_replicates <- length(per_replicate)
  if (length(per_replicate) == 1L) {
    out$varied <- FALSE
    return(out)
  }

  keys <- unique(unlist(lapply(per_replicate, function(x) x$pool_keys)))
  compared <- lapply(per_replicate, function(x) x[names(x) != "pool_keys"])
  out$varied <- !all(vapply(
    compared[-1],
    function(x) identical(x, compared[[1]]),
    logical(1)
  )) ||
    !all(vapply(
      per_replicate[-1],
      function(x) setequal(x$pool_keys, per_replicate[[1]]$pool_keys),
      logical(1)
    ))
  out$pool_keys <- keys
  out
}

#' Did this stage select every unit it could reach?
#'
#' Stage-local. Compares totals, not counts of saturated pools.
#' @noRd
is_stage_census <- function(x) {
  isTRUE(
    !is.na(x$n_actual) && !is.na(x$n_available) && x$n_actual >= x$n_available
  )
}

#' Name a few pools and count the rest
#' @noRd
format_pool_sample <- function(keys, max_shown = 5L) {
  if (length(keys) == 0L) {
    return(NULL)
  }
  if (length(keys) <= max_shown) {
    return(cli::format_inline("{.val {keys}}"))
  }
  # Join truncated keys manually to retain the omitted count.
  shown <- cli::cli_vec(
    keys[seq_len(max_shown)],
    style = list("vec-last" = ", ")
  )
  hidden <- length(keys) - max_shown
  cli::format_inline("{.val {shown}}, and {hidden} more")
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

#' Text cli prints as it stands
#'
#' Frame values such as stratum labels can hold braces, which cli reads as
#' code to evaluate when the text is placed in a message.
#' @noRd
cli_literal <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

#' Render the pool list, and say so when replicates disagreed
#' @noRd
pool_lines <- function(x, label) {
  pools <- format_pool_sample(x$pool_keys)
  if (is_null(pools)) {
    return(NULL)
  }
  if (isTRUE(x$varied)) {
    return(c(
      "i" = cli_literal(cli::format_inline(
        "{label} across replicates: {pools}."
      )),
      "i" = cli::format_inline(
        "Counts describe one of {x$n_replicates} replicate{?s} reporting
         this; the pools reached varied."
      )
    ))
  }
  c("i" = cli_literal(cli::format_inline("{label}: {pools}.")))
}

#' @noRd
warn_size_capped <- function(stage, x) {
  cli_warn(
    c(
      "Stage {stage}: sample size exceeded the pool population in
       {x$n_capped} of {x$n_pools} pool{?s}.",
      "x" = "Requested {x$n_requested} unit{?s}, selected {x$n_actual}.",
      pool_lines(x, "Capped pools"),
      "i" = "Inspect with {.code frame_summary(sample, detail = \"pool\")} and
             the {.field capped} column."
    ),
    class = "samplyr_warning_size_capped",
    stage = stage,
    operation = "population_cap",
    payload = x
  )
}

#' Report a stage that took every unit within reach
#' @noRd
warn_census <- function(stage, x) {
  cli_warn(
    c(
      "Stage {stage}: selected every unit available in the pools it
       executed.",
      "x" = "Requested {x$n_requested} unit{?s}, selected all
             {x$n_actual} available.",
      pool_lines(x, "Exhausted pools"),
      census_cause_lines(x),
      "i" = "This stage contributes no sampling variance. Earlier stages are
             unaffected: the design as a whole is a census only if every
             stage is."
    ),
    class = "samplyr_warning_census",
    stage = stage,
    operation = "population_cap",
    payload = x
  )
}

#' Say why a stage that requested no more than its pools took them whole
#' @noRd
census_cause_lines <- function(x) {
  switch(
    x$cause %||% "",
    single_unit = c(
      "i" = "Every pool holds a single unit, so each was taken whole.",
      "i" = "If this stage was meant to subsample units an earlier stage
             selected, execute that stage on its own and start a new design on
             the result, which records a second phase."
    ),
    frac = c(
      "i" = "The fraction is below 1, but rounding it gave every pool its
             whole size."
    ),
    min_n = c(
      "i" = "The fraction is below 1, but rounding it or raising it to
             {.arg min_n} gave every pool its whole size."
    ),
    NULL
  )
}

#' Report a nominal target above the pool population on a random-size stage
#'
#' Names no selected count, because the realized size is a draw that usually
#' lands below the capped target.
#' @noRd
warn_nominal_capped <- function(stage, x) {
  cli_warn(
    c(
      "Stage {stage}: target sample size exceeded the pool population in
       {x$n_capped} of {x$n_pools} pool{?s}.",
      "x" = "Requested {x$n_requested} unit{?s}, nominal target capped at
             {x$n_available}.",
      pool_lines(x, "Capped pools"),
      "i" = "This is a random-size design: the realized size can still fall
             below the capped target."
    ),
    class = "samplyr_warning_nominal_cap",
    stage = stage,
    operation = "nominal_cap",
    payload = x
  )
}

#' Report PPS Poisson pools that saturated below their reachable target
#'
#' Aggregates only affected pools, so a large pool cannot hide a collapsed one.
#' @noRd
warn_poisson_shortfall <- function(stage, x) {
  cli_warn(
    c(
      "Stage {stage}: PPS Poisson expected sample size fell short of the
       reachable target in {x$n_pools} pool{?s}.",
      "x" = "Reachable {round(x$n_reachable, 1)} unit{?s}, expected
             {round(x$n_expected, 1)}.",
      "x" = "{x$n_clipped} unit{?s} ha{?s/ve} an inclusion probability
             clipped at 1.",
      pool_lines(x, "Affected pools"),
      "i" = "Handle dominant units explicitly with {.arg certainty_size} or
             {.arg certainty_prop}.",
      "i" = "See {.topic selection_methods} for the {.val pps_poisson}
             contract."
    ),
    class = "samplyr_warning_poisson_shortfall",
    stage = stage,
    operation = "poisson_shortfall",
    payload = x
  )
}

#' Report units a fixed-size PPS draw took with certainty by their size
#'
#' A message, since certainty by size is part of the design, not a fault.
#' @noRd
inform_certainty_selected <- function(stage, x) {
  n_hit <- length(x$pool_keys)
  cli_inform(
    c(
      if (n_hit > 0L) {
        "Stage {stage}: {x$n_certain} unit{?s} in {n_hit} of {x$n_pools}
         pool{?s} {qty(x$n_certain)}{?is/are} selected with certainty."
      } else {
        "Stage {stage}: {x$n_certain} unit{?s} {?is/are} selected with
         certainty."
      },
      "i" = "A unit whose share of its pool's size is above 1 / n has chance
             1, and the rest of the take is spread over the other units.",
      pool_lines(x, "Pools"),
      "i" = "Set {.arg certainty_size} or {.arg certainty_prop} in
             {.fn draw} to state the rule in the design, or check before
             drawing with {.fn frame_summary}."
    ),
    class = "samplyr_message_certainty_selected",
    stage = stage,
    operation = "certainty_selected",
    payload = x
  )
}

#' Report strata whose draw outside certainty is a single unit
#'
#' A message, since one unit per stratum can be the design. Counted per
#' parent, which is the number of lonely strata survey will find. A later
#' phase refuses declared variance strata, so its advice leaves them out.
#' @noRd
inform_singleton_strata <- function(stage, x, later_phase = FALSE) {
  pools <- format_pool_sample(x$pool_keys)
  by_alloc <- !is_null(x$alloc) && !is.na(x$alloc)
  header <- paste0(
    "Stage {stage}: {x$n_singleton} strat{?um/a} {?takes/take} a single unit
     outside certainty",
    if (by_alloc) ", with sizes from {.code alloc = {.val {x$alloc}}}",
    if (!is_null(pools) && !isTRUE(x$varied)) ": {pools}" else "",
    "."
  )
  cli_inform(
    c(
      header,
      if (isTRUE(x$varied)) pool_lines(x, "Strata with one unit"),
      "i" = if (later_phase) {
        "Allocate at least two units outside certainty to each, with
         {.code min_n = 2} in {.fn draw}. A second phase cannot group
         strata for the variance."
      } else {
        "Allocate at least two units outside certainty to each, or
         group such strata for the variance with
         {.code stratify_by(variance_strata = )}."
      }
    ),
    class = "samplyr_message_singleton_pool",
    stage = stage,
    operation = "singleton_pool",
    payload = x
  )
}

#' Report strata an explicit `n` names that a parent lacks
#'
#' A message, since a parent can lack a category by design. Counted per
#' parent and stratum. `candidate` words it for `validate_frame()`, which
#' checks every parent the stage could draw from.
#' @noRd
inform_absent_strata <- function(stage, x, candidate = FALSE) {
  parent <- if (candidate) "candidate" else "selected"
  cli_inform(
    c(
      "Stage {stage}: {x$n_absent} strat{?um/a} named in {.arg n}
       {?has/have} no units in {?its/their} {parent} parent.",
      pool_lines(x, "Absent strata"),
      "i" = "Such a stratum takes nothing in that parent, so the parent's
             take falls short of the table's total."
    ),
    class = "samplyr_message_absent_strata",
    stage = stage,
    operation = "absent_strata",
    payload = x
  )
}

#' Report selected units a later stage found empty
#'
#' Raised only under `on_empty = "warn"`.
#' @noRd
warn_empty_parents <- function(stage, x) {
  cli_warn(
    c(
      "Stage {stage}: {x$n_empty} selected unit{?s} of the previous stage
       {?has/have} no rows to sample from.",
      pool_lines(x, "Empty units"),
      "i" = "Each contributes zero to every total, which keeps the estimates
             unbiased. Set {.code on_empty = \"silent\"} in this stage's
             {.fn draw} once that is expected."
    ),
    class = "samplyr_warning_empty_parent",
    stage = stage,
    operation = "empty_parent",
    payload = x
  )
}

#' @noRd
inform_allocation_capped <- function(stage, x) {
  cli_inform(
    c(
      "Allocation capped at the stratum population in {x$n_capped} of
       {x$n_pools} strata.",
      pool_lines(x, "Capped strata"),
      "i" = "{x$n_moved} unit{?s} redistributed across the remaining strata."
    ),
    class = "samplyr_message_allocation_capped",
    stage = stage,
    operation = "allocation_cap",
    payload = x
  )
}

#' Values a message lists, at most `n` of them, as text
#'
#' cli takes a numeric value as the quantity of the plural marker beside it,
#' and fails on a numeric vector, so a message lists ids as text and states
#' the quantity with `cli::qty()`. Numbers are written in full, never as
#' `1e+05`, a classed number such as haven's labelled by its stored value,
#' and a 64-bit integer by its own digits.
#' @noRd
shown_values <- function(x, n = 5L) {
  value_text(utils::head(x, n))
}

#' A column's values as text for a message
#'
#' A number is written as its key text, so never as `1e+05` whatever
#' `scipen`, and a classed number by its stored value, so a code haven
#' declares missing still shows. Anything else is written by
#' `as.character()`.
#' @noRd
value_text <- function(x) {
  if (is.numeric(x) && !inherits(x, "integer64")) {
    return(key_value_text(vctrs::vec_data(x)))
  }
  as.character(x)
}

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
  closest <- which.min(distances)
  if (distances[closest] <= max_dist) {
    return(candidates[[closest]])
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

#' Refuse anything that lands in a `...` reserved for nothing
#'
#' @param dots The caller's `...` as quosures from `enquos()`. Forcing them
#'   would let a stray expression fail first with its own message.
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
      c("This function received an unexpected argument.", bullets),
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

#' Refuse names that belong to nobody in a `...` that is forwarded onward
#'
#' Checks against explicit accepted names, so no downstream argument is forced
#' just to see whether it was used.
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
        "{unnamed} argument{?s} {?was/were} passed positionally into
         {.code ...}.",
        "i" = "{.code ...} is forwarded to {.fn {forwarded_to}}, where a
               positional value is matched to whichever argument is still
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

  if (stray[[1]] %in% derived) {
    abort_samplyr(
      c(
        "{.arg {stray[[1]]}} cannot be supplied here.",
        "i" = "samplyr derives {.arg {stray[[1]]}} from the executed sample
               and its design.",
        "i" = "It cannot be overridden through {.code ...}."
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
      "{.code ...} is forwarded to {.fn {forwarded_to}}; the arguments owned
       here are {.arg {owned}}."
    )
  }
  abort_samplyr(
    c(
      "This function received an unexpected argument.",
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

#' Is each name a column that a sample carries from execution?
#'
#' Exact names, not prefixes: `.weight_adj` is the user's. These columns
#' are protected in a sample and stripped when it is reused as a frame.
#' @noRd
is_samplyr_column <- function(nms) {
  exact <- c(
    ".weight",
    ".sample_id",
    ".stage",
    ".panel",
    ".replicate",
    ".period",
    ".subround",
    ".visit"
  )
  nms %in%
    exact |
    grepl(
      "^\\.(weight|fpc|draw|certainty|reserve|zone|variance_group)_[0-9]+$",
      nms
    ) |
    grepl("^\\.phase[0-9]+_(row|draw_[0-9]+)$", nms)
}

#' The phase a sample is, counting the phases it was drawn from
#' @noRd
sample_phase_index <- function(x) {
  k <- 1L
  prev <- attr(x, "metadata")$prev_phase
  while (is.list(prev) && is_tbl_sample(prev$sample)) {
    k <- k + 1L
    prev <- attr(prev$sample, "metadata")$prev_phase
  }
  k
}

#' The column of a later phase that numbers the rows of this sample
#'
#' A sample reused as a frame gives each of its rows its position, in a
#' column named after its phase, so that a later phase's rows link back to
#' it without any identifier the design declares.
#' @noRd
phase_row_column <- function(x) {
  paste0(".phase", sample_phase_index(x), "_row")
}

#' The columns telling apart the hits of one unit
#'
#' `.draw_k` of this phase's stages, and `.phase<j>_draw_k` carried from an
#' earlier phase.
#' @noRd
hit_columns <- function(nms) {
  grep("^\\.(phase[0-9]+_)?draw_[0-9]+$", nms, value = TRUE)
}

#' The hit numbers of a sample, under the names a later phase reads them by
#'
#' `.draw_k` numbers the hits of a stage that can take a unit more than
#' once. A later phase drawn from the sample carries it as `.phase<j>_draw_k`,
#' so its design can stratify within each hit.
#' @return Named character vector, the carried names by the sample's own.
#' @noRd
phase_draw_columns <- function(x) {
  own <- grep("^\\.draw_[0-9]+$", names(x), value = TRUE)
  stats::setNames(
    sub("^\\.draw_", paste0(".phase", sample_phase_index(x), "_draw_"), own),
    own
  )
}

#' A frame as a new phase drawn from it reads it
#'
#' A sample gains the columns [execute()] gives a new phase drawn from it,
#' its row positions and hit numbers. Any other frame is returned as is.
#' @noRd
with_phase_carried_columns <- function(frame) {
  if (!is_tbl_sample(frame)) {
    return(frame)
  }
  df <- as.data.frame(frame)
  df[[phase_row_column(frame)]] <- seq_len(nrow(df))
  with_phase_draw_columns(df, frame)
}

#' A sample's rows with its hit numbers under their carried names
#' @noRd
with_phase_draw_columns <- function(df, x) {
  carried <- phase_draw_columns(x)
  for (own in names(carried)) {
    df[[carried[[own]]]] <- df[[own]]
  }
  df
}

#' The column names execution writes, which an input may not hold
#'
#' The columns a sample carries, and the ones execution uses on the way
#' before naming them by stage or dropping them. The latter never reach a
#' sample, and `._prev_phase_weight` must survive the stripping of a
#' reused frame.
#' @return The members of `nms` that are reserved.
#' @noRd
samplyr_reserved_names <- function(nms) {
  working <- c(
    ".fpc",
    ".pik",
    ".draw",
    ".certainty",
    ".reserve",
    ".zone",
    ".variance_group",
    "._prev_phase_weight"
  )
  unique(nms[is_samplyr_column(nms) | nms %in% working])
}

#' Validate names before execute() adds sampling columns
#' @noRd
validate_execute_frame_names <- function(
  frame,
  index,
  label = "",
  allow_generated = FALSE,
  call = rlang::caller_env()
) {
  token <- sentence_frame_token(index, label)
  nms <- names(frame)
  if (anyDuplicated(nms) > 0L) {
    duplicated_names <- unique(nms[
      duplicated(nms) | duplicated(nms, fromLast = TRUE)
    ])
    abort_samplyr(
      c(
        "{token} must have unique column names.",
        "x" = "Duplicated names: {.field {duplicated_names}}"
      ),
      class = "samplyr_error_frame_duplicate_names",
      call = call
    )
  }

  if (allow_generated) {
    return(invisible(NULL))
  }

  reserved <- samplyr_reserved_names(nms)
  if (length(reserved) > 0L) {
    abort_samplyr(
      c(
        "{token} uses column names reserved by {.pkg samplyr}.",
        "x" = "Reserved names: {.field {reserved}}",
        "i" = "Rename these input columns before calling {.fn execute}."
      ),
      class = "samplyr_error_frame_reserved_names",
      call = call
    )
  }

  invisible(NULL)
}

#' Collect cluster variables from all stages before the given stage
#' @noRd
collect_ancestor_cluster_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    if (!is_null(spec$clusters)) vars <- c(vars, spec$clusters$vars)
  }
  unique(vars)
}

#' Stratum variables of the stages above, fixed within each of their units
#'
#' A later stage that stratifies by one of them again uses it to pick each
#' parent's row of a take table, not as a category the parent must hold.
#' @noRd
collect_ancestor_strata_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    if (!is_null(spec$strata)) vars <- c(vars, spec$strata$vars)
  }
  unique(vars)
}

#' Identity of the realized ancestor occurrence a stage's units sit inside
#'
#' Adds pool-qualified draw indices for with-replacement ancestors.
#' @noRd
collect_ancestor_occurrence_vars <- function(
  design,
  stage_idx,
  sample,
  call = caller_env()
) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    draw_col <- paste0(".draw_", i)
    if (is_multi_hit_method(spec$draw_spec)) {
      if (!draw_col %in% names(sample)) {
        abort_panel_missing_identity(
          i,
          draw_col,
          occurrence = TRUE,
          call = call
        )
      }
      vars <- c(vars, spec$strata$vars, spec$clusters$vars, draw_col)
    } else if (!is_null(spec$clusters)) {
      vars <- c(vars, spec$clusters$vars)
    }
  }
  unique(vars)
}

#' @noRd
find_duplicate_key_rows <- function(df, vars) {
  key_df <- df[, vars, drop = FALSE]
  dup <- duplicated(key_df) | duplicated(key_df, fromLast = TRUE)
  unique(key_df[dup, , drop = FALSE])
}

#' Test whether a tbl_sample contains multiple replicates
#'
#' A stack as executed is replicated when execution recorded more than one
#' replicate, even when random-size draws left all but one of them empty
#' and the rows show one replicate or none. A row-modified sample is judged
#' by its rows, so one complete replicate filtered from the stack is a
#' single sample. TRUE for `c(1, NA)` by design. Guarded callers reject NA
#' first with `check_single_replicate()`.
#' @noRd
has_multiple_replicates <- function(x) {
  if (!".replicate" %in% names(x)) {
    return(FALSE)
  }
  length(unique(x$.replicate)) > 1L || recorded_replicates(x) > 1L
}

#' Replicates execution recorded for a stack whose rows are unmodified
#'
#' Zero for a sample without that record or with modified rows.
#' @noRd
recorded_replicates <- function(x) {
  if ("rows" %in% sample_modifications(x)) {
    return(0L)
  }
  length(attr(x, "metadata")$replicate_rows)
}

#' Number of replicates in a stack, empty replicates included
#' @noRd
n_replicates <- function(x) {
  max(recorded_replicates(x), length(unique(x$.replicate)))
}

#' Check that a tbl_sample has at most one replicate
#' @noRd
check_single_replicate <- function(x, fn_name, call = caller_env()) {
  if (!".replicate" %in% names(x)) {
    return(invisible(NULL))
  }
  if (anyNA(x$.replicate)) {
    abort_samplyr(
      "{.field .replicate} column contains {.val NA} values.",
      call = call,
      class = "samplyr_error_replicated_sample_unsupported"
    )
  }
  if (has_multiple_replicates(x)) {
    n_reps <- n_replicates(x)
    filled <- unique(x$.replicate)
    first <- if (length(filled) > 0L) min(filled)
    abort_samplyr(
      c(
        "{.fn {fn_name}} requires a single replicate.",
        "i" = "This sample has {n_reps} replicates.",
        "i" = if (is_null(first)) {
          "Every replicate is empty."
        } else {
          "Filter first: {.code x |> filter(.replicate == {first})}"
        }
      ),
      class = "samplyr_error_replicated_sample_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' Detect a tbl_sample whose class was stripped
#'
#' Accepting one as a frame would rerun stage 1 on inherited weights. The
#' column fallback needs the full signature, not a lone `.weight` column.
#' @noRd
looks_like_stripped_tbl_sample <- function(x) {
  if (is_tbl_sample(x) || !is.data.frame(x)) {
    return(FALSE)
  }

  has_provenance <-
    is_sampling_design(attr(x, "design")) &&
    !is_null(attr(x, "stages_executed")) &&
    is.list(attr(x, "metadata"))

  nms <- names(x)
  has_internal_signature <-
    all(c(".weight", ".sample_id", ".stage") %in% nms) &&
    any(grepl("^\\.weight_[0-9]+$", nms)) &&
    any(grepl("^\\.fpc_[0-9]+$", nms))

  has_provenance || has_internal_signature
}

#' Columns whose values the stored design depends on
#' @noRd
protected_sample_cols <- function(data, design, stages_executed) {
  internal <- samplyr_internal_cols(data)
  design_vars <- character(0)
  for (i in stages_executed) {
    stage_spec <- design$stages[[i]]
    if (!is_null(stage_spec$strata)) {
      design_vars <- c(
        design_vars,
        stage_spec$strata$vars,
        stage_spec$strata$variance_strata
      )
    }
    if (!is_null(stage_spec$clusters)) {
      design_vars <- c(design_vars, stage_spec$clusters$vars)
    }
  }
  unique(c(internal, intersect(unique(design_vars), names(data))))
}

#' Order-invariant hash of the protected columns
#'
#' Rows are sorted on every protected column first. `.sample_id` alone is not
#' a key because expanded rows of cluster-final stages repeat it.
#' @noRd
protected_values_hash <- function(data, cols) {
  vals <- lapply(cols, function(col) data[[col]])
  if (nrow(data) > 1L) {
    keys <- unlist(lapply(vals, sort_keys), recursive = FALSE)
    ord <- do.call(order, c(unname(keys), list(method = "radix")))
    vals <- lapply(vals, function(v) v[ord])
  }
  vals <- lapply(vals, hash_ready)
  names(vals) <- cols
  rlang::hash(vals)
}

#' Whether a sample's rows remain in their execution order
#' @noRd
sample_order_intact <- function(x) {
  ids <- x[[".sample_id"]]
  !is_null(ids) && !anyNA(ids) && !is.unsorted(ids, strictly = TRUE)
}

#' Integrity record for an executed sample
#'
#' Authoritative over the per-operation marks, which many table operations
#' bypass. `check_sample_unmodified()` recomputes it.
#' @noRd
sample_integrity_record <- function(data, design, stages_executed) {
  cols <- protected_sample_cols(data, design, stages_executed)
  list(
    n_rows = nrow(data),
    cols = cols,
    hash = protected_values_hash(data, cols),
    col_hashes = integrity_column_hashes(data, cols),
    value_hashes = sample_value_hashes(data, setdiff(names(data), cols))
  )
}

#' One hash per sample column, rows in `.sample_id` order
#'
#' Kept in memory only, like `col_hashes`. Taken over the columns the
#' integrity record does not protect and samplyr did not add, which are
#' the ones a user may edit freely. It tells which still hold the values
#' execution gave them, so `joint_expectation()` matches units on those
#' alone. `.sample_id` survives a reordering, which the hashes then ignore.
#' A factor is read by its labels, so dropping unused levels changes
#' nothing. `NULL` without a usable `.sample_id`.
#' @noRd
sample_value_hashes <- function(data, cols) {
  ids <- data$.sample_id
  if (is_null(ids) || anyNA(ids) || anyDuplicated(ids) > 0L) {
    return(NULL)
  }
  cols <- cols[!is_samplyr_column(cols)]
  ord <- order(ids)
  vapply(
    stats::setNames(cols, cols),
    function(col) {
      v <- vctrs::vec_slice(data[[col]], ord)
      rlang::hash(hash_ready(if (is.factor(v)) as.character(v) else v))
    },
    character(1)
  )
}

#' Sample columns whose values changed since execution
#'
#' Compared column by column with the hashes taken at execution, over the
#' columns those hashes cover. An added column has no hash and counts as
#' changed. `NULL` when the record cannot say: a sample from before the
#' record, rows added or removed, or no `.sample_id`.
#' @noRd
sample_changed_columns <- function(x) {
  integrity <- attr(x, "metadata")$integrity
  recorded <- integrity$value_hashes
  if (is_null(recorded) || nrow(x) != integrity$n_rows) {
    return(NULL)
  }
  df <- as.data.frame(x)
  now <- sample_value_hashes(df, setdiff(names(df), integrity$cols))
  if (is_null(now)) {
    return(NULL)
  }
  names(now)[is.na(recorded[names(now)]) | recorded[names(now)] != now]
}

#' One hash per protected column, reading a factor by its labels
#'
#' Kept in memory only, to name the changed column. Files carry `hash` alone.
#' @noRd
integrity_column_hashes <- function(data, cols) {
  vals <- lapply(cols, function(col) {
    v <- data[[col]]
    if (is.factor(v)) as.character(v) else v
  })
  if (nrow(data) > 1L) {
    keys <- unlist(lapply(vals, sort_keys), recursive = FALSE)
    ord <- do.call(order, c(unname(keys), list(method = "radix")))
    vals <- lapply(vals, function(v) v[ord])
  }
  stats::setNames(
    vapply(vals, function(v) rlang::hash(hash_ready(v)), character(1)),
    cols
  )
}

#' Reserved columns of a sample that its integrity record does not list
#' @noRd
integrity_added_columns <- function(x, integrity) {
  setdiff(samplyr_internal_cols(x), integrity$cols)
}

#' The protected columns a sample no longer matches its record on
#' @noRd
integrity_changed_columns <- function(x, integrity) {
  missing <- setdiff(integrity$cols, names(x))
  if (
    length(missing) > 0L ||
      nrow(x) != integrity$n_rows ||
      is_null(integrity$col_hashes)
  ) {
    return(missing)
  }
  now <- integrity_column_hashes(x, integrity$cols)
  integrity$cols[now != integrity$col_hashes[integrity$cols]]
}

#' Keep only the fields a file records
#' @noRd
integrity_for_file <- function(integrity) {
  if (is_null(integrity)) {
    return(NULL)
  }
  integrity[c("n_rows", "cols", "hash")]
}

#' Per-replicate hashes for the complete-replicate exemption
#' @noRd
replicate_integrity_hashes <- function(
  data,
  cols,
  rep_ids,
  rows = replicate_row_locations(data$.replicate, rep_ids)
) {
  hashes <- lapply(rows, function(i) {
    protected_values_hash(data[i, cols, drop = FALSE], cols)
  })
  setNames(hashes, as.character(rep_ids))
}

#' Row locations of each replicate, found in one pass
#'
#' Element `k` equals `seq_along(replicate)[replicate == rep_ids[k]]`, so a
#' missing id gives an `NA` location in every replicate, as subsetting by
#' `==` does.
#' @noRd
replicate_row_locations <- function(replicate, rep_ids) {
  group <- match(replicate, rep_ids, incomparables = NA)
  rows <- unname(split(
    seq_along(replicate),
    factor(group, levels = seq_along(rep_ids))
  ))
  missing <- which(is.na(replicate))
  if (length(missing) > 0L) {
    rows <- lapply(rows, function(r) {
      r <- sort(c(r, missing))
      r[r %in% missing] <- NA_integer_
      r
    })
  }
  rows
}

#' Compare a sample against its stored integrity record
#'
#' @return "ok", or the failure kind "columns", "rows" or "values".
#' @noRd
verify_sample_integrity <- function(x, integrity) {
  if (!all(integrity$cols %in% names(x))) {
    return("columns")
  }
  # A reserved column the record does not list was written after execution.
  if (length(integrity_added_columns(x, integrity)) > 0L) {
    return("columns")
  }
  if (nrow(x) != integrity$n_rows) {
    return("rows")
  }
  if (
    !identical(protected_values_hash(x, integrity$cols), integrity$hash) &&
      (is_null(integrity$col_hashes) ||
        length(integrity_changed_columns(x, integrity)) > 0L)
  ) {
    return("values")
  }
  "ok"
}

#' Apply integrity-derived modification marks to a tbl_sample
#'
#' Keeps as_tbl_sample() from laundering a stripped-and-restored object.
#' @noRd
apply_integrity_marks <- function(x) {
  integrity <- attr(x, "metadata")$integrity
  if (is_null(integrity)) {
    return(x)
  }
  status <- verify_sample_integrity(x, integrity)
  if (!identical(status, "ok") && !is_complete_replicate(x)) {
    x <- mark_sample_modified(x, status)
  }
  x
}

#' Record a post-execution modification on a tbl_sample
#'
#' `what` is "rows", "columns" or "values", accumulated in `metadata$modified`.
#' @noRd
mark_sample_modified <- function(x, what) {
  meta <- attr(x, "metadata") %||% list()
  meta$modified <- union(meta$modified, what)
  attr(x, "metadata") <- meta
  x
}

#' Logged modifications written directly to metadata$modified
#' @noRd
sample_logged_modifications <- function(x) {
  attr(x, "metadata")$modified %||% character(0)
}

#' Modifications recorded or detected by integrity verification on a tbl_sample
#' @return Character vector, subset of c("rows", "columns", "values").
#' @noRd
sample_modifications <- function(x) {
  mods <- sample_logged_modifications(x)
  if (length(mods) > 0L) {
    return(mods)
  }
  integrity <- attr(x, "metadata")$integrity
  if (is_null(integrity)) {
    return(mods)
  }
  status <- verify_sample_integrity(x, integrity)
  if (identical(status, "ok") || is_complete_replicate(x)) {
    return(character(0))
  }
  status
}

#' Modifications a print or a summary reports
#'
#' A whole replicate kept with `filter(.replicate == r)` is no edit. Once it
#' records `extracted_from`, a later edit shows as on any sample.
#' @noRd
displayed_modifications <- function(x) {
  mods <- sample_modifications(x)
  if (
    identical(mods, "rows") &&
      is_null(attr(x, "metadata")$extracted_from) &&
      !is_null(extracted_replicate_id(x))
  ) {
    return(character(0))
  }
  mods
}

#' Test whether a row-modified sample is exactly one complete replicate
#'
#' Exempts `filter(.replicate == 1)` from the modified-rows check when the rows
#' match their `.sample_id` block and stored per-replicate hash. It needs a
#' row, since only a row names the replicate.
#' @noRd
is_complete_replicate <- function(x) {
  meta <- attr(x, "metadata")
  counts <- meta$replicate_rows
  if (
    is_null(counts) ||
      is_null(names(counts)) ||
      !all(c(".replicate", ".sample_id") %in% names(x))
  ) {
    return(FALSE)
  }
  r <- unique(x$.replicate)
  if (length(r) != 1L || is.na(r)) {
    return(FALSE)
  }
  pos <- match(as.character(r), names(counts))
  if (is.na(pos)) {
    return(FALSE)
  }
  ids <- x$.sample_id
  end <- sum(counts[seq_len(pos)])
  start <- end - counts[pos] + 1L
  structural_ok <- !anyNA(ids) &&
    length(ids) == counts[pos] &&
    anyDuplicated(ids) == 0L &&
    min(ids) == start &&
    max(ids) == end
  if (!structural_ok) {
    return(FALSE)
  }

  integrity <- meta$integrity
  rep_hash <- integrity$replicate_hashes[[as.character(r)]]
  if (!is_null(rep_hash)) {
    if (!all(integrity$cols %in% names(x))) {
      return(FALSE)
    }
    return(identical(protected_values_hash(x, integrity$cols), rep_hash))
  }
  TRUE
}

#' The replicate a sample was extracted as, or NULL
#'
#' A sample that records `extracted_from` was made one sample already. An
#' unmade extraction is one complete replicate of a stack whose rows were
#' changed, by `filter(.replicate == r)` or base indexing, since an
#' unfiltered stack with empty replicates also holds one replicate's rows
#' and stays a stack.
#' @noRd
extracted_replicate_id <- function(x) {
  meta <- attr(x, "metadata")
  if (!is_null(meta$extracted_from)) {
    return(as.integer(meta$extracted_from$replicate))
  }
  if (length(meta$replicate_rows) < 2L || !is_complete_replicate(x)) {
    return(NULL)
  }
  changed <- "rows" %in%
    sample_logged_modifications(x) ||
    (!is_null(meta$integrity) &&
      identical(verify_sample_integrity(x, meta$integrity), "rows"))
  if (!changed) {
    return(NULL)
  }
  as.integer(unique(x$.replicate))
}

#' How far a replicate's `.sample_id` runs past its digest's row numbers
#'
#' A digest numbers the selected rows of each replicate from 1, while
#' `.sample_id` keeps the stack's numbering. The offset is recorded when the
#' replicate becomes a sample of its own, since a settlement can drop its
#' first rows afterwards, and read from the rows of an unmade extraction. It
#' is 0 for any other sample.
#' @noRd
replicate_sample_id_offset <- function(x) {
  offset <- attr(x, "metadata")$extracted_from$sample_id_offset
  if (!is_null(offset)) {
    return(as.integer(offset))
  }
  ids <- x[[".sample_id"]]
  if (length(ids) > 0L && !is_null(extracted_replicate_id(x))) {
    return(as.integer(min(ids)) - 1L)
  }
  0L
}

#' Make one complete replicate of a stack a sample of its own
#'
#' Used where a transformation rebuilds a sample's metadata: a settlement, a
#' weight share, a continuation and a new phase. The stack's counts, seeds
#' and modification mark leave the current state, its empty parents and
#' frame digest are cut to the replicate, and the integrity record is
#' rebuilt from the rows, so a later edit is caught as on any sample. Only
#' `extracted_from` keeps the stack, for a receipt to replay. `.replicate`
#' and `.sample_id` keep their stack values.
#'
#' A replay names the replicate it kept as `r`, since an empty replicate,
#' which a replay on another frame can draw, has no row to name it. `r` is
#' taken as given only for such an empty replicate. A replicate with rows is
#' verified from them.
#' @noRd
normalize_extracted_replicate <- function(x, r = NULL) {
  meta <- attr(x, "metadata")
  if (!is_null(meta$extracted_from)) {
    return(x)
  }
  counts <- meta$replicate_rows
  empty <- !is_null(r) &&
    nrow(x) == 0L &&
    length(counts) >= 2L &&
    identical(unname(counts[as.character(r)]), 0L)
  if (!empty) {
    r <- extracted_replicate_id(x)
  }
  if (is_null(r)) {
    return(x)
  }
  r <- as.integer(r)
  meta$extracted_from <- list(
    replicate = r,
    reps = as.integer(meta$reps %||% length(counts)),
    # Digest traces number rows within the replicate, from 1.
    sample_id_offset = if (empty) {
      as.integer(sum(counts[seq_len(r - 1L)]))
    } else {
      as.integer(min(x$.sample_id)) - 1L
    }
  )
  meta$reps <- NULL
  meta$replicate_rows <- NULL
  meta$replicate_seeds <- NULL
  meta$replicates_complete <- NULL
  meta$modified <- NULL
  own <- function(ep) {
    rep_of <- ep$replicate %||% NA
    is.na(rep_of) || identical(as.integer(rep_of), r)
  }
  meta$empty_parents <- Filter(own, meta$empty_parents %||% list())
  if (!is_null(meta$empty_pools)) {
    meta$empty_pools <- Filter(own, meta$empty_pools)
  }
  meta$frame_digest <- scope_digest_to_replicate(meta$frame_digest, r)
  meta$prev_phase <- get_prev_phase(x, r)
  meta$n_selected <- nrow(x)
  meta$integrity <- sample_integrity_record(
    x,
    get_design(x),
    get_stages_executed(x)
  )
  attr(x, "metadata") <- meta
  x
}

#' The previous phase of a sample, cut to the replicate it is
#'
#' A later phase drawn from a replicated phase 1 keeps the whole stack,
#' and each of its replicates was drawn from its own replicate's rows, in
#' stack order, which its `.phase1_row` numbers. One replicate filtered from
#' it reads that replicate of phase 1, made a sample of its own, as the
#' frame digest and the execution records are read.
#'
#' Only a stack is cut, as execute() decides with the same predicate when it
#' carries the replicates on. A phase 1 that was already a sample of its own,
#' such as one replicate taken from an earlier stack before new replicates
#' were drawn from it, stays whole: the `.replicate` its rows keep numbers
#' the earlier execution, not this one.
#' @noRd
get_prev_phase <- function(x, r = extracted_replicate_id(x)) {
  meta <- attr(x, "metadata")
  prev <- meta$prev_phase
  if (
    !is_null(meta$extracted_from) ||
      is_null(r) ||
      !is_tbl_sample(prev$sample) ||
      !has_multiple_replicates(prev$sample) ||
      all(prev$sample$.replicate %in% r)
  ) {
    return(prev)
  }
  rows <- which(prev$sample$.replicate %in% r)
  prev$sample <- normalize_extracted_replicate(prev$sample[rows, ], r = r)
  prev
}

#' Integrity-aware realization status of a tbl_sample
#'
#' The integrity record decides when present, overriding the marks either way.
#' One complete replicate counts as intact. Without a record the marks decide.
#' A stage continuation of a modified sample is modified too: its own record
#' verifies, but its weights carry the parent's change. `inherited` names
#' that change.
#' @return list(ok, mods, inherited), mods joining the marks and the
#'   integrity failure.
#' @noRd
sample_realization_status <- function(x) {
  mods <- sample_logged_modifications(x)
  meta <- attr(x, "metadata")
  integrity <- meta$integrity
  parent <- meta$continued_from
  inherited <- if (isTRUE(parent$realization_modified)) {
    parent$realization_changes %||% "rows"
  } else {
    character(0)
  }
  status_of <- function(mods) {
    list(
      ok = length(mods) == 0L && length(inherited) == 0L,
      mods = mods,
      inherited = inherited
    )
  }

  if (!is_null(integrity)) {
    status <- verify_sample_integrity(x, integrity)
    if (identical(status, "ok") || is_complete_replicate(x)) {
      return(status_of(character(0)))
    }
    return(status_of(union(mods, status)))
  }

  if (
    length(mods) == 0 ||
      (identical(mods, "rows") && is_complete_replicate(x))
  ) {
    return(status_of(character(0)))
  }
  status_of(mods)
}

#' Refuse a materialized occasion where the joint probabilities are not yet built
#'
#' First-order probabilities are exact and [as_svydesign()] exports the
#' occasion. The second-order joint is not built.
#' @noRd
check_no_materialized_occasion <- function(x, fn_name, call = caller_env()) {
  occasion <- attr(x, "metadata")$occasion
  if (is_null(occasion)) {
    return(invisible(NULL))
  }
  realized <- sample_occasion_phrase(attr(x, "metadata"))
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not take a materialized occasion.",
      "x" = "This sample realizes {realized}, which is an
             activation of a master rather than a selection of its own.",
      "i" = "For how two occasions overlap, ask the master, which can also
             be asked about occasions it has not materialized:
             {.code joint_expectation(master, period = , subround = )}.",
      "i" = "For the master's own joint probabilities:
             {.code joint_expectation(master, frame)}."
    ),
    class = "samplyr_error_occasion_joint_unsupported",
    call = call
  )
}

#' Check that a tbl_sample still matches its executed realization
#'
#' @param provisional_ok Whether an occasion of a master still being drawn is
#'   accepted, for a route that reads only the occasion's own rows.
#' @noRd
check_sample_unmodified <- function(
  x,
  fn_name,
  provisional_ok = FALSE,
  call = caller_env()
) {
  if (!provisional_ok) {
    check_occasion_not_provisional(x, fn_name, call = call)
  }
  status <- sample_realization_status(x)
  if (status$ok) {
    return(invisible(NULL))
  }
  mods <- status$mods
  integrity <- attr(x, "metadata")$integrity
  changed <- if (is_null(integrity)) {
    character(0)
  } else {
    integrity_changed_columns(x, integrity)
  }

  bullets <- character(0)
  added <- character(0)
  if ("rows" %in% mods) {
    bullets <- c(
      bullets,
      "x" = "Rows were removed, added, or duplicated after {.fn execute}."
    )
  }
  if ("columns" %in% mods) {
    gone <- intersect(changed, setdiff(integrity$cols, names(x)))
    added <- if (is_null(integrity)) {
      character(0)
    } else {
      integrity_added_columns(x, integrity)
    }
    if (length(added) > 0L) {
      bullets <- c(
        bullets,
        "x" = cli_literal(cli::format_inline(
          "{.field {added}} {?was/were} added after {.fn execute}, and
           samplyr reserves {?its name/their names} for the columns it
           writes."
        ))
      )
    }
    if (length(gone) > 0L) {
      bullets <- c(
        bullets,
        "x" = cli_literal(cli::format_inline(
          "{.field {gone}} {?was/were} dropped or renamed after {.fn execute}."
        ))
      )
    } else if (
      length(added) == 0L && !("values" %in% mods && length(changed) > 0L)
    ) {
      # An overwrite is named by the values bullet below.
      bullets <- c(
        bullets,
        "x" = "Internal design columns (e.g. {.field .weight}, {.field .fpc_*}) or design-referenced strata/cluster columns were overwritten, dropped or renamed after {.fn execute}."
      )
    }
  }
  if ("values" %in% mods) {
    bullets <- c(
      bullets,
      "x" = if (length(changed) > 0L) {
        cli_literal(cli::format_inline(
          "The values of {.field {changed}} no longer match the executed realization."
        ))
      } else {
        "Protected values (weights, design metadata, or strata/cluster identifiers) no longer match the executed realization."
      }
    )
  }

  if (length(status$inherited) > 0L) {
    bullets <- c(
      bullets,
      "x" = cli_literal(cli::format_inline(
        "It continues a sample whose {.field {status$inherited}} changed after
       {.fn execute}, and its weights carry that change."
      ))
    )
  }
  weights_only <- identical(changed, ".weight") && !"rows" %in% mods
  # Do not advise operations that also refuse transformed samples.
  advice <- if (identical(sample_weight_contract(x), "shared")) {
    c(
      "i" = "This sample's weights were shared with a linked target population, and the recorded transformation addresses its rows by position.",
      "i" = "Share weights again from the source sample rather than repairing this one: {.code share_weights(source, ...)}."
    )
  } else if (length(mods) == 0L) {
    c(
      "i" = "Continue the sample as executed, from a listing of every selected unit: {.code execute(sample, listing)}.",
      "i" = "For domain (subpopulation) analysis, convert the full sample first, then subset the design: {.code subset(as_svydesign(full_sample), condition)}."
    )
  } else if (
    weights_only &&
      fn_name %in% c("as_svydesign", "as_svrepdesign")
  ) {
    c(
      "i" = "Weights adjusted for nonresponse or calibrated belong on the exported design. Export the sample as executed, then adjust the design, for instance with {.fn survey::calibrate} or {.fn survey::postStratify}."
    )
  } else {
    c(
      "i" = "For domain (subpopulation) analysis, convert the full sample first, then subset the design: {.code subset(as_svydesign(full_sample), condition)}, or with srvyr: {.code as_survey_design(full_sample) |> filter(condition)}.",
      "i" = "To subsample an executed sample, run a second phase: {.code sampling_design() |> draw(...) |> execute(full_sample)}."
    )
  }

  # A variance grouping written by hand is declared on the design instead.
  if (any(grepl("^\\.variance_group_[0-9]+$", added))) {
    advice <- c(
      "i" = "To group strata for the variance, declare the grouping before
             the draw with {.code stratify_by(variance_strata = )} and
             execute the design again.",
      advice
    )
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} requires a sample that still matches its executed design.",
      bullets,
      advice
    ),
    class = "samplyr_error_modified_sample",
    call = call
  )
}

#' Refuse a later phase whose previous phase no longer matches its execution
#'
#' The two-phase export, and every route that composes the phases, reads the
#' previous phase's rows as the whole first phase. Rows removed after its
#' execution give that phase other probabilities and another variance, so
#' no such route represents it. Random groups read only replicate totals and
#' do not come here.
#' @noRd
check_prev_phase_unmodified <- function(x, fn_name, call = caller_env()) {
  prev <- get_prev_phase(x)$sample
  if (!is_tbl_sample(prev)) {
    return(invisible(NULL))
  }
  status <- sample_realization_status(prev)
  if (status$ok) {
    return(invisible(NULL))
  }
  mods <- union(status$mods, status$inherited)
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot export a phase drawn from a modified sample.",
      "x" = "The previous phase was modified after {.fn execute}
             ({.field {mods}} changed).",
      "i" = "The export reads that phase's rows as the whole first phase, so
             removed rows would give it other probabilities and another
             variance.",
      "i" = "To subsample some units of phase 1, such as the eligible ones,
             draw phase 2 from phase 1 as executed with the screening
             variable as a phase-2 stratum, then subset the exported design.",
      "i" = "Replicates of the whole design, each phase 1 modified the same
             way, still export with {.code type = \"random_groups\"}."
    ),
    class = "samplyr_error_modified_sample",
    call = call
  )
}

#' Label each row of a key table
#'
#' Positional, one label per row. `format_key_labels()` deduplicates.
#' @noRd
key_labels <- function(df, vars) {
  if (nrow(df) == 0) {
    return(character(0))
  }
  if (length(vars) == 0L) {
    return(rep("", nrow(df)))
  }
  do.call(
    paste,
    c(lapply(df[, vars, drop = FALSE], value_text), list(sep = "/"))
  )
}

#' Every distinct key of a set of rows, as the user's values
#'
#' Does not truncate, so "and 12 more" stays out of the quoted keys.
#' @noRd
format_key_labels <- function(df, vars) {
  if (nrow(df) == 0) {
    return(character(0))
  }
  unique(key_labels(df, vars))
}

#' A parent path as the user's values, one level per stage
#'
#' Levels join with " > ", variables within a level with "/". A variable in
#' no `levels` entry, such as a draw index, is a level of its own.
#' @noRd
path_labels <- function(df, vars, levels = list()) {
  if (nrow(df) == 0) {
    return(character(0))
  }
  groups <- Filter(length, lapply(levels, function(lv) lv[lv %in% vars]))
  groups <- c(groups, as.list(setdiff(vars, unlist(groups))))
  groups <- groups[order(vapply(groups, function(g) min(match(g, vars)), 1))]
  parts <- lapply(groups, function(g) key_labels(df, g))
  do.call(paste, c(parts, list(sep = " > ")))
}

#' Each earlier stage's cluster variables, in stage order
#' @noRd
ancestor_cluster_levels <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(list())
  }
  levels <- lapply(design$stages[seq_len(stage_idx - 1L)], function(s) {
    s$clusters$vars
  })
  Filter(length, levels)
}

#' The stratification variables a pool's label shows
#'
#' Leaves out the variables that repeat the parent's own identifier.
#' @noRd
strata_label_vars <- function(strata_spec) {
  strata_spec$label_vars %||% strata_spec$vars
}
