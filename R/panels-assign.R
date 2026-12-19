## Panel assignment

# Random fixed quotas within ordered blocks. Certainty units are permanent
# unless `certainty = "assigned"`, as under subrounds().

#' Normalize the `panels` argument to a count and an optional schedule
#'
#' @return `NULL`, or a list with `k`, `r_min`, `block_size`, `schedule`,
#'   `stage`, `small_pool`, and `from_plan` for an `svyplan_schedule`
#'   (read by `resolve_small_pools()`).
#' @noRd
normalize_panel_input <- function(
  panels,
  panel_stage = NULL,
  small_pool = NULL,
  call = caller_env()
) {
  if (is_null(panels)) {
    check_small_pool_applicable(
      small_pool,
      has_schedule = FALSE,
      has_panels = FALSE,
      call = call
    )
    check_panel_stage_applicable(panel_stage, call = call)
    return(NULL)
  }
  stage <- normalize_panel_stage(panel_stage, call = call)
  if (is_svyplan_schedule(panels)) {
    return(normalize_plan_panels(
      panels,
      stage = stage,
      small_pool = small_pool,
      call = call
    ))
  }
  if (inherits(panels, "samplyr_subrounds")) {
    return(normalize_subrounds(panels, stage, small_pool, call = call))
  }
  if (is.data.frame(panels)) {
    spec <- normalize_panel_schedule(panels, call = call)
    spec$small_pool <- normalize_small_pool(small_pool, call = call)
    spec$stage <- stage
    return(spec)
  }
  # Several counts read as issued and reserve sizes, which panels are not.
  if (is.numeric(panels) && length(panels) > 1L) {
    abort_samplyr(
      c(
        "{.arg panels} must be one count, the number of equal random panels,
         not {length(panels)} sizes.",
        "i" = "To field part of the sample at a later occasion, divide it into
               panels and activate those panels later with a rotation
               schedule, as described in {.help panel_assignment}."
      ),
      class = "samplyr_error_panel_count",
      call = call
    )
  }
  if (
    !is.numeric(panels) ||
      length(panels) != 1 ||
      !is_integerish_numeric(panels) ||
      panels < 2 ||
      panels > .Machine$integer.max
  ) {
    abort_samplyr(
      c(
        "{.arg panels} must be a single integer >= 2, a rotation schedule, or
         {.fn subrounds}.",
        "i" = "One panel does not divide the sample."
      ),
      class = "samplyr_error_panel_count",
      call = call
    )
  }
  k <- as.integer(round(panels))
  check_small_pool_applicable(
    small_pool,
    has_schedule = FALSE,
    has_panels = TRUE,
    call = call
  )
  list(
    k = k,
    r_min = 1L,
    block_size = panel_block_size(k, 1L),
    schedule = NULL,
    small_pool = NULL,
    stage = stage
  )
}

#' Periods as a schedule: period `p` is active at occasion `p` only
#'
#' In the schedule, every period has a separate occasion, and
#' `certainty = "assigned"` keeps certainty units in their stratum's pool, so
#' each unit belongs to one period.
#' @noRd
normalize_subrounds <- function(split, stage, small_pool, call = caller_env()) {
  policy <- normalize_small_pool(small_pool, call = call)
  if (identical(policy, "permanent")) {
    abort_samplyr(
      c(
        "{.arg small_pool} cannot be {.val permanent} with {.fn subrounds}.",
        "i" = "A unit active in every subround is visited in each of them,
               and subrounds are visited once.",
        "i" = "Give each pool at least as many units as subrounds, or use
               fewer subrounds."
      ),
      class = "samplyr_error_subrounds_small_pool",
      call = call
    )
  }
  k <- split$k
  spec <- normalize_panel_schedule(
    data.frame(panel = seq_len(k), period = 1L, subround = seq_len(k)),
    call = call
  )
  # Every subround requires a unit of each pool, so no rotation groups.
  spec$reporting <- NULL
  spec$small_pool <- policy
  spec$stage <- stage
  spec$certainty <- "assigned"
  spec
}

#' Translate the startup partition from a planning schedule
#' @noRd
normalize_plan_panels <- function(
  plan,
  stage,
  small_pool,
  call = caller_env()
) {
  check_svyplan_schedule(plan, "panels", call = call)
  policy <- normalize_small_pool(small_pool, call = call)
  if (identical(policy, "permanent")) {
    abort_samplyr(
      c(
        "{.arg small_pool} cannot be {.val permanent} with an
         {.cls svyplan_schedule}.",
        "i" = "The overlap of an {.cls svyplan_schedule} assumes that every
               unit rotates, and permanent units do not rotate."
      ),
      class = "samplyr_error_plan_small_pool",
      call = call
    )
  }

  expected <- plan$panel_parameters
  if (identical(expected$k, 1L)) {
    check_small_pool_applicable(
      small_pool,
      has_schedule = FALSE,
      has_panels = FALSE,
      call = call
    )
    check_panel_stage_applicable(stage, call = call)
    return(NULL)
  }

  startup <- plan$schedule[plan$schedule$selection == "startup", ]
  tail <- plan$tail_commitments[
    plan$tail_commitments$selection == "startup",
    ,
    drop = FALSE
  ]
  # The plan's wave is the place in the rotation pattern, not a time.
  tail$active <- rep(TRUE, nrow(tail))
  cols <- c("panel", "period", "subround", "active", "visit")
  startup <- rbind(startup[cols], tail[cols])
  order <- svyplan_draw_occasions(plan, startup)
  startup <- startup[order <= max(order[startup$active]), cols]
  spec <- normalize_panel_schedule(startup, min_panels = 1L, call = call)
  same <- identical(spec$k, expected$k) &&
    identical(spec$r_min, expected$r_min) &&
    identical(spec$block_size, expected$block_width)
  if (!same) {
    abort_samplyr(
      "The {.cls svyplan_schedule} panel parameters do not match its startup schedule.",
      class = "samplyr_error_svyplan_schedule",
      call = call
    )
  }
  spec$small_pool <- "error"
  spec$stage <- stage
  spec$from_plan <- TRUE
  spec
}

#' Which stage owns the panel assignment
#'
#' A stage number, since labels are optional and need not be unique. `NULL`
#' means the first executed stage.
#' @noRd
normalize_panel_stage <- function(panel_stage, call = caller_env()) {
  if (is_null(panel_stage)) {
    return(NULL)
  }
  ok <- is.numeric(panel_stage) &&
    length(panel_stage) == 1L &&
    is_integerish_numeric(panel_stage) &&
    panel_stage >= 1
  if (!ok) {
    abort_samplyr(
      c(
        "{.arg panel_stage} must be a single stage number of 1 or more.",
        "i" = "It names the stage whose selected units are assigned to
               panels, and the units of later stages have the panel of their
               parent."
      ),
      class = "samplyr_error_panel_stage_value",
      call = call
    )
  }
  as.integer(round(panel_stage))
}

#' @noRd
check_panel_stage_applicable <- function(panel_stage, call = caller_env()) {
  if (is_null(panel_stage)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg panel_stage} requires {.arg panels}.",
      "x" = "No {.arg panels} was given, so no panel is assigned.",
      "i" = "Give {.arg panels} as a count or a rotation schedule, or omit
             {.arg panel_stage}."
    ),
    class = "samplyr_error_panel_stage_not_applicable",
    call = call
  )
}

#' Resolve the assignment stage against the execution about to run
#'
#' Checked against the resolved schedule, not the design, so a partial
#' execution that stops before the named stage is rejected.
#' @noRd
resolve_panel_stage <- function(spec, executed, design, call = caller_env()) {
  if (is_null(spec)) {
    return(spec)
  }
  if (is_null(spec$stage)) {
    check_panel_stage_reserve(executed[1], design, call = call)
    return(spec)
  }
  stage <- spec$stage
  if (!stage %in% executed) {
    n_stages <- length(design$stages)
    abort_samplyr(
      c(
        "{.arg panel_stage} must name a stage drawn by this call.",
        "x" = if (stage > n_stages) {
          "Stage {stage} was named, and the design has {n_stages} stage{?s}."
        } else {
          "Stage {stage} was named, and this execution covers
           {cli::qty(length(executed))}stage{?s} {executed}."
        },
        "i" = "Panels are assigned to the units selected at a stage, so the
               stage must be drawn."
      ),
      class = "samplyr_error_panel_stage_unexecuted",
      call = call
    )
  }
  check_panel_stage_reserve(stage, design, call = call)
  spec
}

#' Stop with an error for panels assigned at the stage with a reserve
#'
#' A panel would split a pool's list, so the release order would no longer
#' apply within one work list. Panels at the other stages do not change the
#' list.
#' @noRd
check_panel_stage_reserve <- function(stage, design, call = caller_env()) {
  if (is.na(stage) || is_null(design$stages[[stage]]$draw_spec$reserve)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Panels cannot be assigned at stage {stage}, which has a
       {.arg reserve}.",
      "i" = "Assign them at another stage with {.arg panel_stage}."
    ),
    class = "samplyr_error_panel_stage_reserve",
    call = call
  )
}

#' The small-pool policy, and where it does and does not apply
#'
#' An occasion activating `r` of `k` panels has no active unit in a pool of
#' `m` units exactly when `m <= k - r`. The policy governs only that case, and
#' only with a schedule, since a scalar `panels` has no `r_min`.
#' @noRd
normalize_small_pool <- function(small_pool, call = caller_env()) {
  if (is_null(small_pool)) {
    return("error")
  }
  if (
    !is.character(small_pool) ||
      length(small_pool) != 1L ||
      !small_pool %in% c("error", "permanent")
  ) {
    abort_samplyr(
      c(
        "{.arg small_pool} must be {.val error} or {.val permanent}.",
        "i" = "With {.val error}, {.fn execute} stops when the schedule would
               give a pool no active unit. With {.val permanent}, the
               units of such a pool are active at every occasion."
      ),
      class = "samplyr_error_small_pool_value",
      call = call
    )
  }
  small_pool
}

#' @noRd
check_small_pool_applicable <- function(
  small_pool,
  has_schedule,
  has_panels,
  call = caller_env()
) {
  if (is_null(small_pool)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg small_pool} requires a rotation schedule.",
      "x" = if (has_panels) {
        "{.arg panels} is a count, which declares no occasion."
      } else {
        "No {.arg panels} was given."
      },
      "i" = "Give a schedule with {.field panel}, {.field period} and
             optionally {.field active} columns, or omit
             {.arg small_pool}."
    ),
    class = "samplyr_error_small_pool_not_applicable",
    call = call
  )
}

#' Under a schedule with cohorts, the stages below the panels are drawn again
#'
#' They are drawn for each cohort at the occasion it opens, from that
#' occasion's listing. A design with no stage below the panels therefore has
#' nothing to draw again, and drawing those stages in the assignment call
#' would give every cohort the same units.
#' @param executed The stages drawn once this call ends.
#' @noRd
check_cohort_stages <- function(
  spec,
  design,
  assignment_stage,
  executed,
  call = caller_env()
) {
  if (is_null(spec) || !schedule_has_cohorts(spec$schedule)) {
    return(invisible(NULL))
  }
  n_stages <- length(design$stages)
  if (assignment_stage >= n_stages) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel requires a stage
         below the panels.",
        "x" = "The panels are assigned at stage {assignment_stage}, the last
               stage of the design.",
        "i" = "The units of a cohort are drawn under the units of its panel,
               at the occasion where it opens. Without {.field visit}, each
               panel keeps its units for its whole life."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  # Its master is never complete, and no reserve is exported for an occasion.
  listed <- which(vapply(
    design$stages,
    function(stage) {
      !is_null(stage$draw_spec$reserve)
    },
    logical(1)
  ))
  if (length(listed) > 0L) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel accepts no
         reserve.",
        "x" = "{cli::qty(length(listed))}Stage{?s} {listed}
               {cli::qty(length(listed))}{?has/have} a {.arg reserve}.",
        "i" = "Each cohort is drawn separately, so the master is never complete
               and cannot be finalized and exported as a whole, and the
               reserve of an occasion cannot be exported.",
        "i" = "Without {.field visit}, each panel keeps its units for its
               whole life, and the completed master can be finalized and
               exported."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  # The units drawn before are left out of a new cohort, and its weights are
  # set on the entire listing only for an equal-probability draw of named units.
  cohort_stage <- design$stages[[assignment_stage + 1L]]
  method <- cohort_stage$draw_spec$method
  if (
    is_null(cohort_stage$clusters) ||
      !method %in% c("srswor", "systematic")
  ) {
    abort_samplyr(
      c(
        "A schedule that opens several cohorts per panel requires equal
         probabilities and named units at the stage below the panels.",
        "x" = if (is_null(cohort_stage$clusters)) {
          "Stage {assignment_stage + 1L} has no {.fn cluster_by}."
        } else {
          "Stage {assignment_stage + 1L} uses {.val {method}}."
        },
        "i" = "A new cohort excludes the units drawn by earlier cohorts, and its
               weights include those units only when every unit of the listing
               has the same inclusion probability. Use {.val srswor} or
               {.val systematic}, with {.fn cluster_by} naming the units."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  below <- executed[executed > assignment_stage]
  if (length(below) > 0L) {
    abort_samplyr(
      c(
        "With a schedule that opens several cohorts per panel, the stages
         below the panels are drawn one cohort at a time.",
        "x" = "This call also includes {cli::qty(length(below))}stage{?s}
               {below}.",
        "i" = "Execute through stage {assignment_stage} now, then draw each
               cohort where it opens:
               {.code execute(master, listing, period = p, subround = s)}."
      ),
      class = "samplyr_error_cohort_stages",
      call = call
    )
  }
  invisible(NULL)
}

#' Everything one stage contributes to a panel assignment
#'
#' Unit identity, pool variables, certainty column, control order, multi-hit
#' status and unit label, resolved together so they stay consistent.
#' @param stage_num The assignment stage, an index into `design$stages`.
#' @param sample The realized sample, read for the identity columns.
#' @noRd
panel_assignment_context <- function(
  design,
  stage_num,
  sample,
  call = caller_env()
) {
  spec <- design$stages[[stage_num]]
  draw_col <- stage_column("draw", stage_num)
  # With-replacement panel units require draw IDs.
  multi_hit <- is_multi_hit_method(spec$draw_spec)
  if (multi_hit && !draw_col %in% names(sample)) {
    abort_panel_missing_identity(
      stage_num,
      draw_col,
      occurrence = TRUE,
      call = call
    )
  }
  clustered <- !is_null(spec$clusters)
  ancestors <- collect_ancestor_occurrence_vars(
    design,
    stage_num,
    sample,
    call = call
  )

  context <- list(
    stage_num = stage_num,
    stage_spec = spec,
    clustered = clustered,
    multi_hit = multi_hit,
    ancestor_vars = ancestors,
    # Qualify restarted draw indices by strata.
    key_vars = if (clustered) {
      unique(c(
        ancestors,
        spec$strata$vars,
        spec$clusters$vars,
        if (multi_hit) draw_col
      ))
    } else {
      ".sample_id"
    },
    pool_vars = unique(c(ancestors, spec$strata$vars)),
    certainty_col = stage_column("certainty", stage_num),
    control = spec$draw_spec$control,
    unit = if (multi_hit) {
      "occurrence"
    } else if (clustered) {
      "cluster"
    } else {
      "element"
    }
  )

  missing <- setdiff(
    c(context$key_vars, context$pool_vars),
    names(sample)
  )
  if (length(missing) > 0) {
    abort_panel_missing_identity(
      stage_num,
      missing,
      occurrence = FALSE,
      call = call
    )
  }
  context
}

#' Assignment-stage units with no row left, from the records of empty units
#'
#' A unit whose descendants were found empty at a later stage, or were not
#' selected by a random-size draw, is absent from the sample, so the assignment would split the rest of its pool as if the unit
#' were never drawn. One row per unit, from the recorded rows of the stage above
#' the empty one.
#' @noRd
vanished_assignment_units <- function(records, sample, context) {
  key_vars <- context$key_vars
  rows <- lapply(records, function(r) {
    if (
      r$stage <= context$stage_num ||
        is_null(r$rows) ||
        !all(key_vars %in% names(r$rows))
    ) {
      return(NULL)
    }
    r$rows
  })
  rows <- vctrs::vec_rbind(!!!Filter(Negate(is_null), rows))
  if (is_null(rows) || nrow(rows) == 0L) {
    return(sample[0, , drop = FALSE])
  }
  rows <- rows[!vctrs::vec_in(rows[key_vars], sample[key_vars]), , drop = FALSE]
  rows[
    !duplicated(rows[key_vars]),
    intersect(names(sample), names(rows)),
    drop = FALSE
  ]
}

#' Copy each unit's panel into the recorded rows of its empty parents
#'
#' Those rows become zero rows at export, and they are activated at an
#' occasion with the panel of their unit.
#' @noRd
panel_empty_parents <- function(records, assigned, key_vars) {
  # An unknown record stays `NULL`.
  if (is_null(records)) {
    return(NULL)
  }
  units <- assigned[
    !duplicated(assigned[key_vars]),
    c(key_vars, ".panel"),
    drop = FALSE
  ]
  lapply(records, function(r) {
    if (is_null(r$rows) || !all(key_vars %in% names(r$rows))) {
      return(r)
    }
    at <- vctrs::vec_match(r$rows[key_vars], units[key_vars])
    r$rows$.panel <- units$.panel[at]
    r
  })
}

#' Report the treatment of certainty units under a panel count
#'
#' A count declares no occasions, so it can mean rotation groups or a
#' one-visit split. Only certainty units distinguish the two, and the second
#' requires subrounds(). A schedule declares rotation, so it is not reported.
#' @noRd
inform_panel_certainty <- function(pools, k, stage) {
  certain <- Filter(function(pool) identical(pool$class, "certainty"), pools)
  if (length(certain) == 0L) {
    return(invisible(NULL))
  }
  n_certainty <- sum(vapply(
    certain,
    function(pool) length(pool$indices),
    integer(1)
  ))
  n_pools <- length(certain)
  labels <- vapply(certain, format_pool_stratum, character(1))
  stratified <- !all(labels == "(unstratified)")
  inform_samplyr(
    c(
      "Stage {stage}: {n_certainty} certainty unit{?s} in {n_pools}
       pool{?s} {qty(n_certainty)}{?is/are} assigned outside the rotating
       panels.",
      "i" = "{qty(n_certainty)}{?It/They} will be active at every occasion of a
             rotation schedule.",
      "i" = "Panel sizes in {qty(n_pools)}{?that pool/those pools} can differ
             by two.",
      if (stratified) {
        c("i" = cli_literal(cli::format_inline("Pools: {.val {labels}}.")))
      },
      "i" = "For a one-visit partition such as fieldwork months, use
             {.code panels = subrounds({k})}."
    ),
    class = "samplyr_message_panel_certainty",
    stage = stage,
    operation = "panel_certainty",
    payload = list(
      pool_keys = if (stratified) labels else character(0),
      n_certainty = n_certainty,
      n_pools = n_pools
    )
  )
}

#' Assign panel labels by blocked random quota within frozen pools
#'
#' @return The sample with a `.panel` column, and the record for the receipt.
#' @noRd
assign_panels <- function(result, spec, context, call = caller_env()) {
  k <- spec$k
  block <- spec$block_size
  key_vars <- context$key_vars

  if (!context$clustered) {
    unit_rows <- seq_len(nrow(result))
    rows_of_unit <- NULL
  } else {
    row_keys <- make_group_key(result, key_vars)
    unit_rows <- which(!duplicated(row_keys))
    rows_of_unit <- match(row_keys, row_keys[unit_rows])
  }

  units <- result[unit_rows, , drop = FALSE]
  pools <- panel_pools(
    units,
    context,
    split_certainty = !is_subrounds_spec(spec)
  )

  # Resolve every pool before consuming RNG state.
  pools <- resolve_small_pools(pools, spec, call = call)
  if (is_null(spec$schedule)) {
    inform_panel_certainty(pools, k, context$stage_num)
  }

  panel <- integer(length(unit_rows))
  pool_records <- vector("list", length(pools))
  for (p in seq_along(pools)) {
    pool <- pools[[p]]
    idx <- panel_pool_order(units, pool$indices, context$control)
    assigned <- assign_blocked_panels(length(idx), k, block, spec$reporting)
    panel[idx] <- assigned$panel
    pool_records[[p]] <- list(
      stratum = pool$stratum,
      class = pool$class,
      activation = pool$activation,
      permanent_reason = pool$permanent_reason,
      size = length(idx),
      keys = make_group_key(units[idx, , drop = FALSE], key_vars),
      blocks = assigned$blocks,
      quotas = block_quotas(assigned$panel, assigned$blocks, k)
    )
  }

  result$.panel <- if (is_null(rows_of_unit)) panel else panel[rows_of_unit]

  record <- list(
    algorithm = "blocked_random_quota",
    # Version 7 indexes the schedule by period and subround. Version 8 writes
    # unit keys as key_value_text() does, independent of scipen.
    version = 8L,
    panels = k,
    assignment_stage = context$stage_num,
    block_size = block,
    r_min = spec$r_min,
    unit = context$unit,
    key_vars = key_vars,
    pool_vars = context$pool_vars,
    control_ordered = length(context$control) > 0L,
    # Permanence is defined at the assignment stage.
    certainty = if (is_subrounds_spec(spec)) "assigned" else "permanent",
    small_pool_policy = spec$small_pool %||% "error",
    schedule = spec$schedule,
    pools = pool_records
  )

  list(sample = result, record = record)
}

#' Resolve every pool's activation before any assignment is drawn
#'
#' A rotating pool is small when it has at most `k - r_min` units or, with
#' reporting periods, at most the number of groups inactive in the period
#' with the fewest active groups. A promoted pool is not selection-certain,
#' so callers test `activation`, not `class`.
#' @noRd
resolve_small_pools <- function(pools, spec, call = caller_env()) {
  policy <- spec$small_pool %||% "error"
  reporting <- spec$reporting
  threshold <- reporting$threshold %||% (spec$k - spec$r_min)

  pools <- lapply(pools, function(pool) {
    if (identical(pool$class, "certainty")) {
      pool$activation <- "permanent"
      pool$permanent_reason <- "selection_certainty"
    } else {
      pool$activation <- "rotating"
      pool$permanent_reason <- NA_character_
    }
    pool
  })

  certain <- vapply(
    pools,
    function(pool) identical(pool$activation, "permanent"),
    logical(1)
  )
  if (isTRUE(spec$from_plan) && any(certain)) {
    abort_samplyr(
      c(
        "Units selected with certainty cannot be assigned to the panels of
         an {.cls svyplan_schedule}.",
        "i" = "Pass a schedule written as a data frame with {.field panel},
               {.field period} and {.field active} columns. With such a
               schedule, certainty units are active at every occasion."
      ),
      class = "samplyr_error_plan_certainty",
      call = call
    )
  }

  # No schedule means no occasion can be short.
  if (is_null(spec$schedule)) {
    return(pools)
  }

  short <- vapply(
    pools,
    function(pool) {
      identical(pool$activation, "rotating") &&
        length(pool$indices) <= threshold
    },
    logical(1)
  )
  if (!any(short)) {
    return(pools)
  }

  n_short <- sum(short)
  sizes <- vapply(pools[short], function(pool) length(pool$indices), integer(1))
  labels <- paste0(
    vapply(pools[short], format_pool_stratum, character(1)),
    " (",
    sizes,
    ")"
  )

  if (identical(policy, "error") && is_subrounds_spec(spec)) {
    abort_samplyr(
      c(
        "Every subround requires units from every pool.",
        "x" = "{qty(n_short)}{n_short} pool{?s} {?has/have} fewer units than
               the {spec$k} subrounds, so some subround would have none of
               {qty(n_short)}{?its/their} units: {.val {labels}}.",
        "i" = "Give each pool at least {spec$k} units, ideally a multiple of
               {spec$k} so that every subround has the same number, or use
               fewer subrounds."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }
  if (identical(policy, "error") && !is_null(reporting)) {
    abort_samplyr(
      c(
        "A rotation schedule must give every pool an active unit in each
         reporting period.",
        "x" = "{qty(n_short)}{n_short} pool{?s} {?has/have} at most
               {threshold} unit{?s} for {reporting$groups} rotation
               groups, of which the period with fewest active groups has
               {reporting$groups - threshold}, so some period would include
               none of {qty(n_short)}{?its/their} units: {.val {labels}}.",
        "i" = "Use fewer rotation groups, activate more groups per period,
               select more units per pool, or set
               {.code small_pool = \"permanent\"} to activate
               {qty(n_short)}{?this pool/these pools} at every occasion."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }
  if (identical(policy, "error")) {
    abort_samplyr(
      c(
        "A rotation schedule must give every pool an active unit.",
        "x" = "{qty(n_short)}{n_short} pool{?s} {?has/have} at most
               {threshold} unit{?s} for {spec$k} panels and
               {.field r_min} = {spec$r_min}, so some occasion would include none
               of {qty(n_short)}{?it/them}: {.val {labels}}.",
        "i" = "Use fewer panels, activate more panels per occasion, select
               more units per pool, or set {.code small_pool = \"permanent\"} to
               activate {qty(n_short)}{?this pool/these pools} at every
               occasion."
      ),
      class = "samplyr_error_panel_small_pool",
      call = call
    )
  }

  for (p in which(short)) {
    pools[[p]]$activation <- "permanent"
    pools[[p]]$permanent_reason <- "small_pool"
  }
  warn_samplyr(
    c(
      "!" = "{qty(n_short)}{n_short} pool{?s} {?is/are} too small to rotate
             and {?is/are} now active at every occasion: {.val {labels}}.",
      "i" = "{qty(n_short)}{?Its/Their} units do not rotate, so occasion
             sizes, overlap and repeated interviews increase."
    ),
    class = "samplyr_warning_panel_small_pool",
    call = call
  )
  pools
}

#' A pool's stratum, as a short label
#'
#' `empty` is the label of an unstratified pool.
#' @noRd
format_pool_stratum <- function(pool, empty = "(unstratified)") {
  if (is_null(pool$stratum) || length(pool$stratum) == 0L) {
    return(empty)
  }
  paste0(
    names(pool$stratum),
    " = ",
    vapply(pool$stratum, function(v) format(v)[1], character(1)),
    collapse = ", "
  )
}

#' The number of active units in each block of a pool at an occasion
#'
#' Fails with "incorrect number of dimensions" when `quotas` came back from
#' JSON as a list rather than a matrix.
#' @noRd
pool_take <- function(pool, panels) {
  as.integer(rowSums(pool$quotas[, panels, drop = FALSE]))
}

#' Split assignment units into frozen pools
#'
#' Strata within the realized ancestor occurrence, each split into rotating
#' and certainty parts unless the assignment is periods, which keeps
#' certainty units with the others. Pool order is deterministic for seed
#' reproducibility.
#' @noRd
panel_pools <- function(units, context, split_certainty = TRUE) {
  if (length(context$pool_vars) == 0L) {
    indices <- list(seq_len(nrow(units)))
    key_df <- NULL
  } else {
    groups <- split_row_indices(units, context$pool_vars)
    indices <- groups$indices
    key_df <- groups$key_df
  }

  certainty <- if (split_certainty) {
    panel_certainty_flag(units, context$certainty_col)
  } else {
    rep(FALSE, nrow(units))
  }

  pools <- list()
  for (g in seq_along(indices)) {
    idx <- indices[[g]]
    stratum <- if (is_null(key_df)) {
      NULL
    } else {
      as.list(key_df[g, , drop = FALSE])
    }
    parts <- list(
      rotating = idx[!certainty[idx]],
      certainty = idx[certainty[idx]]
    )
    for (class in names(parts)) {
      if (length(parts[[class]]) > 0L) {
        pools[[length(pools) + 1L]] <- list(
          stratum = stratum,
          class = class,
          indices = parts[[class]]
        )
      }
    }
  }
  pools
}

#' Selection certainty at the assignment stage, and only there
#'
#' Certainty of an ancestor does not determine whether the units of this
#' stage rotate.
#' @noRd
panel_certainty_flag <- function(units, certainty_col) {
  if (!certainty_col %in% names(units)) {
    return(rep(FALSE, nrow(units)))
  }
  flag <- as.logical(units[[certainty_col]])
  !is.na(flag) & flag
}

#' Order the units of one pool before blocking
#'
#' Control order if declared, else realized order. The sort is stable.
#' @noRd
panel_pool_order <- function(units, idx, control_quos) {
  if (length(control_quos) == 0L || length(idx) <= 1L) {
    return(idx)
  }
  idx[control_order(units[idx, , drop = FALSE], control_quos)]
}

#' Blocked random quota labels for one pool
#'
#' @param m Pool size in assignment units.
#' @param k Number of panels.
#' @param block Block size, from `panel_block_size()`.
#' @param reporting Rotation groups from `schedule_period_groups()`, or
#'   `NULL`. With groups, a partial block covers the groups before their
#'   subrounds.
#' @return `panel`, the labels in pool order, and `blocks`, their sizes.
#' @noRd
assign_blocked_panels <- function(
  m,
  k,
  block = panel_block_size(k, 1L),
  reporting = NULL
) {
  if (m == 0L) {
    return(list(panel = integer(0), blocks = integer(0)))
  }

  # Permute panel labels while keeping deterministic quotas.
  labels <- sample.int(k)
  if (!is_null(reporting)) {
    labels <- spread_panel_order(
      labels,
      reporting$group,
      reporting$subround
    )
  }
  labels <- labels[rep_len(seq_len(k), m)]
  sizes <- panel_block_sizes(m, block)

  panel <- integer(m)
  start <- 0L
  for (size in sizes) {
    at <- start + seq_len(size)
    # Avoid bare `sample()` on length-one pools.
    panel[at] <- labels[at][sample.int(size)]
    start <- start + size
  }
  list(panel = panel, blocks = sizes)
}

#' Reorder a random permutation of panels to cover groups first
#'
#' Each next label comes from the group used least so far, then from the
#' subround used least, and the permutation breaks the remaining ties. The
#' first `g` labels then contain `g` distinct groups, spread over subrounds.
#' @param perm A random permutation of the panels.
#' @noRd
spread_panel_order <- function(perm, group, subround) {
  k <- length(perm)
  rank <- match(seq_len(k), perm)
  group_used <- integer(max(group))
  sub_used <- integer(max(subround))
  left <- rep(TRUE, k)
  out <- integer(k)
  for (i in seq_len(k)) {
    cand <- which(left)
    pick <- cand[order(
      group_used[group[cand]],
      sub_used[subround[cand]],
      rank[cand]
    )[1L]]
    out[i] <- pick
    left[pick] <- FALSE
    group_used[group[pick]] <- group_used[group[pick]] + 1L
    sub_used[subround[pick]] <- sub_used[subround[pick]] + 1L
  }
  out
}

#' Sizes of the consecutive blocks of one pool
#'
#' A pool under one block is one block. A remainder spreads over full blocks.
#' @noRd
panel_block_sizes <- function(m, block) {
  m <- as.integer(m)
  block <- as.integer(block)
  if (m < block) {
    return(m)
  }
  n_full <- m %/% block
  tail <- m %% block
  base <- tail %/% n_full
  extra <- tail %% n_full
  rep(block + base, n_full) + c(rep(1L, extra), rep(0L, n_full - extra))
}

#' Realized panel quotas of each block
#' @noRd
block_quotas <- function(panel, sizes, k) {
  quotas <- matrix(0L, nrow = length(sizes), ncol = k)
  start <- 0L
  for (b in seq_along(sizes)) {
    quotas[b, ] <- tabulate(panel[start + seq_len(sizes[b])], k)
    start <- start + sizes[b]
  }
  quotas
}
