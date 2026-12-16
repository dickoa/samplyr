# Report PPS Poisson pools below 95 percent of their reachable target.
poisson_shortfall_tolerance <- 0.95

#' Report a per-pool selection diagnostic, aggregate it later
#'
#' Leaves signal per pool. `execute()` issues one aggregated condition per
#' stage.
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
#' A population cap also includes the stage totals, which replace leaf sums.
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

#' Report a stage at which every unit was selected, with a cause that the
#' cap does not detect
#'
#' A population cap is signalled only where a request exceeds a pool. A
#' fraction below 1, rounded up or raised to `min_n`, can select every unit
#' of every pool without a cap, and so can any sample size below the first
#' stage when every pool contains one unit, which is the case when an earlier
#' stage's units are subsampled as a new stage. A sample size equal to every
#' pool's size, or a fraction of exactly 1, requests the census and is not
#' reported. On a stage that was also capped, the event is merged with the
#' cap's event and adds only its cause.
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
  pool_keys = character(0),
  certainty = FALSE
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
    n_clipped = as.integer(n_clipped),
    certainty = certainty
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
    abort_internal(
      "Internal error: unhandled selection outcome {.val {outcome}}."
    )
  )
}

#' The quantity a count gives cli's pluralization
#'
#' cli reads a quantity as an integer, so a count above the integer range
#' is given as 2, which pluralizes the same way.
#' @noRd
plural_quantity <- function(n) {
  cli::qty(if (is.na(n)) n else min(n, 2))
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
  certainty <- unlist(field("certainty"))
  if (length(certainty)) {
    out$certainty <- any(certainty)
  }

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
#' flags that the replicates differ, and `n_keyed` keeps the first
#' replicate's count of keyed pools, which the other counts describe.
#' @noRd
merge_replicate_aggregates <- function(per_replicate) {
  out <- per_replicate[[1]]
  out$n_replicates <- length(per_replicate)
  out$n_keyed <- length(out$pool_keys)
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

#' Was every unit within reach of this stage selected?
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

#' Render the pool list, and report when replicates disagreed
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
  warn_samplyr(
    c(
      "Stage {stage}: the requested sample size exceeds the number of units in
       {x$n_capped} of {x$n_pools} pool{?s}, and every unit of
       {qty(x$n_capped)}{?that pool/those pools} is selected.",
      "x" = "Requested {x$n_requested}
             {plural_quantity(x$n_requested)}unit{?s}, selected {x$n_actual}.",
      pool_lines(x, "Capped pools"),
      "i" = "Weights can differ across pools when some are sampled and others
             are selected in full. Every capped pool is listed in the {.field
             pool_keys} field of the warning's {.field payload}, and its size
             in the {.field capped} rows of {.code frame_summary(sample, detail
             = \"pool\")}."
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
  warn_samplyr(
    c(
      "Stage {stage}: every unit of every pool is selected.",
      "x" = "Requested {x$n_requested}
             {plural_quantity(x$n_requested)}unit{?s}, selected all
             {x$n_actual} available.",
      pool_lines(x, "Exhausted pools"),
      census_cause_lines(x),
      "i" = "The sampling variance of this stage is zero. Earlier stages are
             unaffected, and the design is a census only when every unit is
             selected at every stage."
    ),
    class = "samplyr_warning_census",
    stage = stage,
    operation = "population_cap",
    payload = x
  )
}

#' Report why every unit was selected at a stage that requested no more than
#' its pools
#' @noRd
census_cause_lines <- function(x) {
  switch(
    x$cause %||% "",
    single_unit = c(
      "i" = "Every pool has a single unit, so each pool is selected in full.",
      "i" = "To subsample the units selected at an earlier stage, execute that
             stage alone and draw a new design from the result, which records a
             second phase."
    ),
    frac = c(
      "i" = "The fraction is below 1, but after rounding the sample size of
             every pool equals its size."
    ),
    min_n = c(
      "i" = "The fraction is below 1, but after rounding or raising to {.arg
             min_n} the sample size of every pool equals its size."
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
  warn_samplyr(
    c(
      "Stage {stage}: the target expected sample size exceeds the number of
       units in {x$n_capped} of {x$n_pools} pool{?s}.",
      "x" = "Requested {x$n_requested}
             {plural_quantity(x$n_requested)}unit{?s}, target capped at
             {x$n_available}.",
      pool_lines(x, "Capped pools"),
      "i" = "With a random-size method, the realized sample size can be smaller
             than the capped target."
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
  warn_samplyr(
    c(
      "Stage {stage}: the expected sample size under {.val pps_poisson} is
       below the reachable target in {x$n_pools} pool{?s}.",
      "x" = "Reachable {round(x$n_reachable, 1)} unit{?s}, expected
             {round(x$n_expected, 1)}.",
      "x" = "{x$n_clipped} unit{?s} ha{?s/ve} an inclusion probability
             clipped at 1.",
      pool_lines(x, "Affected pools"),
      "i" = if (isTRUE(x$certainty)) {
        "Lower {.arg certainty_size} or {.arg certainty_prop} so that more
         dominant units are selected with certainty."
      } else {
        "Select dominant units with certainty through {.arg certainty_size} or
         {.arg certainty_prop}."
      },
      "i" = "See {.topic selection_methods} for the target and expected sample
             sizes under {.val pps_poisson}."
    ),
    class = "samplyr_warning_poisson_shortfall",
    stage = stage,
    operation = "poisson_shortfall",
    payload = x
  )
}

#' Report units selected with certainty by their size in a fixed-size PPS draw
#'
#' A message, since certainty by size is part of the design, not a fault.
#' @noRd
inform_certainty_selected <- function(stage, x) {
  n_hit <- x$n_keyed %||% length(x$pool_keys)
  inform_samplyr(
    c(
      if (n_hit > 0L) {
        "Stage {stage}: {x$n_certain} unit{?s} in {n_hit} of {x$n_pools}
         pool{?s} {qty(x$n_certain)}{?is/are} selected with certainty."
      } else {
        "Stage {stage}: {x$n_certain} unit{?s} {?is/are} selected with
         certainty."
      },
      "i" = "A unit whose share of the total size of its pool is above 1 / n
             has an inclusion probability of 1, and the rest of the sample size
             is allocated to the other units.",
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
#' A message, because one unit per stratum can be the design. Counted per
#' parent, which is the number of lonely strata that survey finds. A later
#' phase rejects declared variance strata, so its advice omits them.
#' @noRd
inform_singleton_strata <- function(stage, x, later_phase = FALSE) {
  pools <- format_pool_sample(x$pool_keys)
  by_alloc <- !is_null(x$alloc) && !is.na(x$alloc)
  header <- paste0(
    "Stage {stage}: {x$n_singleton} strat{?um/a} {?has/have} a sample size of
     one unit outside certainty",
    if (by_alloc) ", with sizes from {.code alloc = {.val {x$alloc}}}",
    if (!is_null(pools) && !isTRUE(x$varied)) ": {pools}" else "",
    "."
  )
  inform_samplyr(
    c(
      header,
      if (isTRUE(x$varied)) pool_lines(x, "Strata with one unit"),
      "i" = if (later_phase) {
        "Allocate at least two units outside certainty to each, with {.code
         min_n = 2} in {.fn draw}. In a second phase, strata cannot be
         collapsed for the variance."
      } else {
        "Allocate at least two units outside certainty to each, or collapse
         such strata into variance strata with {.code
         stratify_by(variance_strata = )}."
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
  inform_samplyr(
    c(
      "Stage {stage}: {x$n_absent} strat{?um/a} named in {.arg n}
       {?has/have} no units in {?its/their} {parent} parent.",
      pool_lines(x, "Absent strata"),
      "i" = "No unit is selected from such a stratum in that parent, so the
             sample size of the parent is smaller than the total of the table."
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
  warn_samplyr(
    c(
      "Stage {stage}: {x$n_empty} selected unit{?s} of the previous stage
       {?has/have} no rows to sample from.",
      pool_lines(x, "Empty units"),
      "i" = "Each has a total of zero, so the estimates remain unbiased when
             the unit has no eligible population. A unit that could not be
             listed or reached is a nonresponse, not an empty unit.",
      "i" = "Set {.code on_empty = \"silent\"} in this stage's {.fn draw} when
             empty units are expected."
    ),
    class = "samplyr_warning_empty_parent",
    stage = stage,
    operation = "empty_parent",
    payload = x
  )
}

#' @noRd
inform_allocation_capped <- function(stage, x) {
  inform_samplyr(
    c(
      "The allocation exceeds the number of units in {x$n_capped} of
       {x$n_pools} strata, and {qty(x$n_capped)}{?that stratum is/those
       strata are} selected in full.",
      pool_lines(x, "Capped strata"),
      "i" = "{x$n_moved} unit{?s} {?is/are} reallocated to the other strata."
    ),
    class = "samplyr_message_allocation_capped",
    stage = stage,
    operation = "allocation_cap",
    payload = x
  )
}
