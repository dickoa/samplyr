## Variance strata: the strata a variance estimator reads at one stage

## Declared variance strata, checked before any draw

#' The frame of a stage, in a single frame or a list of registers
#' @noRd
variance_strata_stage_frame <- function(frame, stage_idx) {
  if (is.data.frame(frame)) {
    return(frame)
  }
  if (is.list(frame) && stage_idx <= length(frame)) frame[[stage_idx]]
}

#' The number of declared variance strata containing drawn units
#'
#' Read from the frame as `check_variance_strata()` reads it, and `NA` when
#' the grouping is missing in a pool with units drawn outside certainty, or
#' differs between the rows of such a pool.
#' @noRd
count_declared_variance_strata <- function(design, stage_idx, frame) {
  x <- declared_variance_pools(design, stage_idx, frame)
  if (is_null(x)) {
    return(NA_integer_)
  }
  g <- declared_pool_groups(x, frame)
  if (is_null(g$group)) {
    return(NA_integer_)
  }
  length(unique(g$group[x$drawn[g$pool] > 0]))
}

## Routes that do not read declared variance strata yet

#' Whether any stage of a design declares variance strata
#' @noRd
design_declares_variance_strata <- function(design) {
  any(vapply(
    design$stages,
    function(stage) !is_null(stage$strata$variance_strata),
    logical(1)
  ))
}

#' Whether the stages a sample has drawn declare variance strata
#'
#' A declaration on a stage not drawn yet has no effect on the variance.
#' @noRd
sample_declares_variance_strata <- function(
  s,
  stages = get_stages_executed(s)
) {
  design <- get_design(s)
  design$stages <- design$stages[stages]
  design_declares_variance_strata(design)
}

#' Whether a sample or one of its earlier phases declares variance strata
#'
#' Each phase is read for the stages the next one was drawn from.
#' @noRd
sample_chain_declares_variance_strata <- function(x) {
  s <- x
  stages <- get_stages_executed(x)
  while (is_tbl_sample(s)) {
    if (sample_declares_variance_strata(s, stages)) {
      return(TRUE)
    }
    prev <- sample_prev_phase(s)
    s <- prev$sample
    if (is_tbl_sample(s)) {
      stages <- prev$stages %||% get_stages_executed(s)
    }
  }
  FALSE
}

#' The route of a sample that composes declared variance strata, or NULL
#'
#' Phases (two-phase samples, occasions and windows), shared weights and
#' finalized reserves build their variance from more than the draw of the
#' stage, and each requires a separate derivation before it reads the
#' declaration.
#' @noRd
variance_strata_route <- function(x) {
  if (!sample_chain_declares_variance_strata(x)) {
    return(NULL)
  }
  if (!is_null(sample_prev_phase(x))) {
    variance_strata_phase_route
  } else if (identical(sample_weight_contract(x), "shared")) {
    "a sample with shared weights"
  } else if (holds_settled_reserve(x)) {
    "a finalized reserve"
  } else if (holds_unfielded_units(x)) {
    "a sample with units recorded as not fielded"
  }
}

variance_strata_phase_route <-
  "a sample drawn in phases, such as an occasion or a window"

#' Stop with an error for a route that composes a sample with declared
#' variance strata
#' @noRd
check_variance_strata_route <- function(x, fn_name, call = caller_env()) {
  route <- variance_strata_route(x)
  if (is_null(route)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not read declared variance strata for {route}.",
      "x" = "Its variance composes more than the stage's own draw, and that
             composition is not derived with variance strata yet.",
      "i" = "Export the sample the strata were declared on, or remove
             {.arg variance_strata}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' The row of an export that rejects declared variance strata on its route
#'
#' Both exports reject the route right after the check of PRNs reused
#' across hits, and
#' random groups repeat the whole design instead.
#' @noRd
variance_strata_route_row <- function(row, route, determined_by) {
  if (
    is_null(route) ||
      identical(row$status, "not_applicable") ||
      identical(row$estimator, "Random groups") ||
      identical(row$class, "samplyr_error_prn_repeated_parent")
  ) {
    return(row)
  }
  row$status <- "unsupported"
  row$determined_by <- determined_by
  row$class <- "samplyr_error_variance_strata_unsupported"
  row$note <- paste0("Declared variance strata are not read for ", route)
  row$phase <- NA_integer_
  row$stage <- NA_integer_
  row$sample_risk <- NA_character_
  row
}

#' Stop with an error for a frame stack whose components declare variance
#' strata
#' @noRd
check_stack_variance_strata <- function(x, fn_name, call = caller_env()) {
  declared <- vapply(x, sample_declares_variance_strata, logical(1))
  if (!any(declared)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not read declared variance strata in a frame
       stack.",
      "x" = "Frame{?s} {.val {names(x)[declared]}} declare{?s/} them, and
             the variance of a stack is not derived with them yet.",
      "i" = "Export the sample of each frame separately, or remove
             {.arg variance_strata}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' Stop with an error for a joint matrix of a stage read in collapsed
#' variance strata
#'
#' Its units are read as drawn with replacement, which no joint inclusion
#' probability describes.
#' @noRd
check_collapsed_joint <- function(df, design, stage_idx, call = caller_env()) {
  collapsed <- stage_variance_strata(df, design, stage_idx)$collapsed
  if (!any(collapsed)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg pps} cannot give joint inclusion probabilities to
       {stage_token(design, stage_idx)}, which collapses strata into its
       variance strata.",
      "x" = "The units of collapsed strata are read as drawn with
             replacement, which a joint matrix does not describe.",
      "i" = "Export without {.arg pps}, which reads the collapsed strata with
             replacement."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' Whether every unit a stage drew outside certainty is read in collapsed
#' variance strata
#' @noRd
stage_all_collapsed <- function(df, design, stage_idx) {
  variance <- stage_variance_strata(df, design, stage_idx)
  certain <- variance$certain %||%
    (df[[stage_column("certainty", stage_idx)]] %in% TRUE)
  any(variance$collapsed) && all(variance$collapsed | certain)
}

## What the variance preflight reads of declared variance strata

#' Whether each declaring stage collapses design strata, from the sample or
#' the frame
#'
#' One entry per stage that declares variance strata. `known` is FALSE from
#' the design alone, which cannot show whether a variance stratum contains
#' one design stratum or several. `pooled` indicates that some units are
#' read in collapsed strata, `kept` that some drawn units keep their design
#' form, and `certain` that some units are certainty units or in a take-all
#' stratum. At a later stage the frame contains parents that a draw may not
#' select, so the frame determines the facts only when every parent shows
#' the same pattern.
#' @noRd
declared_variance_facts <- function(design, frame = NULL, sample = NULL) {
  declared <- which(vapply(
    design$stages,
    function(stage) !is_null(stage$strata$variance_strata),
    logical(1)
  ))
  if (length(declared) == 0L) {
    return(NULL)
  }
  lapply(stats::setNames(declared, declared), function(k) {
    declared_stage_facts(design, k, frame, sample)
  })
}

#' @noRd
declared_stage_facts <- function(design, k, frame, sample) {
  if (is_tbl_sample(sample)) {
    if (!k %in% get_stages_executed(sample)) {
      return(list(stage = k, known = FALSE))
    }
    df <- report_export_rows(sample)
    variance <- stage_variance_strata(df, design, k)
    certain <- variance$certain %||% rep(FALSE, nrow(df))
    certain1 <- export_stage1_certain(sample)
    return(list(
      stage = k,
      known = TRUE,
      pooled = any(variance$collapsed),
      kept = any(!variance$collapsed & !certain),
      certain = any(certain),
      rebuilt = first_stage_rebuilt(design, certain1),
      certain1 = certain1,
      determined_by = "sample"
    ))
  }
  frame <- variance_strata_stage_frame(frame, k)
  x <- if (is.data.frame(frame)) declared_variance_pools(design, k, frame)
  g <- if (!is_null(x)) declared_pool_groups(x, frame)
  if (is_null(g$group)) {
    return(list(stage = k, known = FALSE))
  }
  drawn <- x$drawn[g$pool] > 0
  per_group <- tabulate(g$group[drawn], nbins = max(c(0L, g$group)))
  pooled <- drawn & per_group[g$group] > 1L
  kept <- drawn & !pooled
  certain <- x$takes[g$pool] >= x$pools_n[g$pool] |
    x$n_certain[g$pool] > 0
  parent <- x$parent[g$pool]
  pattern <- unique(data.frame(
    pooled = as.vector(tapply(pooled, parent, any)),
    kept = as.vector(tapply(kept, parent, any))
  ))
  list(
    stage = k,
    known = nrow(pattern) <= 1L || stages_take_every_parent(design, k),
    pooled = any(pooled),
    kept = any(kept),
    certain = any(certain),
    rebuilt = k == 1L &&
      first_stage_rebuilt(
        design,
        any(x$n_rule_certain > 0) ||
          (length(design$stages) > 1L &&
            any(x$pools_n > 0 & x$takes >= x$pools_n))
      ),
    determined_by = "frame"
  )
}

#' Whether the generic replicate types rebuild stage 1 around certainty
#'
#' They do for a first stage drawn by PPS without replacement or with
#' certainty units, and then read each certainty unit as a separate
#' stratum, so a collapsed stratum with such a unit is not a mix of
#' fractions there. With a stage below, a unit of probability one, as in a
#' take-all stratum, is such a unit.
#' @noRd
first_stage_rebuilt <- function(design, certainty) {
  identical(survey_stage_kind(design$stages[[1]]$draw_spec), "pps_wor") ||
    isTRUE(certainty)
}

#' Does stage 1 of a sample contain units that the generic types convert as
#' certainty units?
#'
#' Read from the spec the export builds, as it reads it.
#' @noRd
export_stage1_certain <- function(sample) {
  design <- get_design(sample)
  spec <- flag_probability_one(export_stage_spec(
    export_rows(sample, design, notify = FALSE),
    design,
    get_stages_executed(sample)
  ))
  any(spec$stage[[1]]$certainty %in% TRUE)
}

#' Whether every stage above `k` selects every unit of the frame
#'
#' Then every parent in the frame is selected, so the frame
#' determines the collapsed strata of stage `k`.
#' @noRd
stages_take_every_parent <- function(design, k) {
  if (k <= 1L) {
    return(TRUE)
  }
  for (j in seq_len(k - 1L)) {
    draw <- design$stages[[j]]$draw_spec
    whole <- identical(draw$frac, 1) && is_null(draw$n)
    if (!whole) {
      return(FALSE)
    }
  }
  TRUE
}

#' Whether every unit that stage 1 drew outside certainty is read in
#' collapsed variance strata
#'
#' `FALSE` when stage 1 declares none or some drawn unit keeps its design
#' stratum, `NA` when neither the frame nor the sample shows it.
#' @noRd
declared_first_stage_pooled <- function(declared, stage) {
  fact <- Find(function(f) identical(f$stage, stage), declared %||% list())
  if (is_null(fact)) {
    return(FALSE)
  }
  if (!isTRUE(fact$known)) {
    return(NA)
  }
  fact$pooled && !fact$kept
}

#' One preflight row, read with the declared variance strata of each stage
#'
#' Every export that reads collapsed strata approximates the variance within
#' each design stratum by the variation between them. The jackknife and
#' bootstrap of survey reject a first stage with collapsed strata and any
#' sampling fraction, RWYB a stage that collapses some strata and keeps
#' others, and a joint matrix any collapsed stratum. Without a frame these
#' are risks.
#' @noRd
declared_variance_row <- function(row, facts) {
  for (fact in facts) {
    row <- declared_stage_row(row, fact)
  }
  row
}

#' @noRd
declared_stage_row <- function(row, facts) {
  if (is_null(facts) || identical(row$status, "not_applicable")) {
    return(row)
  }
  if (isTRUE(facts$known) && !facts$pooled) {
    return(row)
  }
  k <- facts$stage %||% 1L
  type <- regmatches(row$call, regexpr('type = "[A-Za-z0-9_]+"', row$call))
  type <- if (length(type)) gsub('type = |"', "", type) else NA_character_
  joint <- grepl("pps = ", row$call, fixed = TRUE)
  refusal <- if (joint && k == 1L) {
    "a joint matrix does not describe units read with replacement"
  } else if (
    k == 1L &&
      type %in% c("JK1", "JKn", "bootstrap") &&
      !isTRUE(facts$rebuilt) &&
      (facts$kept %||% TRUE || facts$certain %||% TRUE)
  ) {
    paste0(
      "survey's jackknife and bootstrap cannot combine a collapsed stratum",
      " with one that keeps its sampling fraction"
    )
  } else if (identical(type, "rwyb") && (facts$kept %||% TRUE)) {
    paste0(
      "RWYB uses one method per stage, so it cannot combine collapsed strata",
      " with strata that keep their sampling fraction"
    )
  }
  if (identical(type, "random_groups")) {
    return(row)
  }
  if (!is_null(refusal)) {
    if (isTRUE(facts$known)) {
      # The export rejects the mix before survey rejects JK1 on a stratified
      # first stage.
      first <- !identical(row$status, "unsupported") ||
        (identical(type, "JK1") &&
          identical(row$class, "samplyr_error_svrep_conversion_failed"))
      if (first) {
        row$status <- "unsupported"
        row$class <- "samplyr_error_variance_strata_unsupported"
        row$note <- paste0(
          "Design strata of stage ",
          k,
          " are collapsed, and ",
          refusal
        )
        row$determined_by <- facts$determined_by
        row$stage <- k
      }
      return(row)
    }
    risk <- paste0(
      "Not supported if design strata of stage ",
      k,
      " are collapsed, because ",
      refusal,
      " (samplyr_error_variance_strata_unsupported)"
    )
    row$sample_risk <- if (is.na(row$sample_risk)) {
      risk
    } else {
      paste(row$sample_risk, risk, sep = ". ")
    }
  }
  if (identical(row$status, "unsupported")) {
    return(row)
  }
  # These types replicate stage 1 and read a later stage only inside
  # certainty PSUs.
  first_only <- k > 1L && type %in% first_stage_replicate_types
  if (first_only && identical(facts$certain1, FALSE)) {
    return(row)
  }
  note <- paste0(
    "The variance strata of stage ",
    k,
    if (first_only) {
      " enter only inside PSUs selected with certainty, where they"
    },
    " read the units of collapsed design strata as drawn with replacement, ",
    "which adds a nonnegative term between the strata"
  )
  row$status <- "approximate"
  row$note <- if (is.na(row$note)) note else paste(row$note, note, sep = ". ")
  if (identical(row$stage, NA_integer_)) {
    row$stage <- k
  }
  row
}
