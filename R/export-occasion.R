## Export of a materialized occasion

# An occasion is a two-phase sample. Its activation identifiers, strata, and counts
# come from the frozen assignment. Each block activates its quota by SRSWOR.

#' An occasion must carry the master it was activated from
#'
#' [survey::twophase()] builds the first-phase design from every phase-1 row
#' and marks the active ones with `subset`, so the master's rows are needed
#' and nothing can reconstruct the units the occasion did not keep. Every export
#' route checks it through `survey_validate_phase_support()`: without the
#' link, a replicate route would read the occasion as a single-phase sample and
#' leave the activation out of the variance.
#' @noRd
check_occasion_carries_master <- function(
  x,
  phase_info,
  fn_name,
  call = caller_env()
) {
  if (is_null(sample_occasion(x)) || survey_is_activation(phase_info)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} needs the master this occasion was activated from.",
      "x" = "This sample realizes {sample_occasion_phrase(x)} but
             carries no link to it.",
      "i" = "The master is the first phase of the export, so materialize the
             occasion again from it:
             {.code execute(master, {occasion_code(
               sample_panel_record(x)$schedule, sample_occasion(x)$occasion)})}."
    ),
    class = "samplyr_error_occasion_no_master",
    call = call
  )
}

#' Which master designs an activation can be exported on top of
#'
#' [survey::twophase()] takes no `pps` specification at phase 1, so a master
#' whose units carry unequal inclusion probabilities has no exact
#' linearization there. Dropping the specification would return the
#' with-replacement approximation without saying so.
#' @noRd
check_activation_phase1_supported <- function(
  design,
  stages_executed,
  fpc,
  call = caller_env()
) {
  kinds <- vapply(
    stages_executed,
    function(i) survey_stage_kind(design$stages[[i]]$draw_spec),
    character(1)
  )

  if (any(kinds == "unsupported")) {
    methods <- vapply(
      stages_executed[kinds == "unsupported"],
      function(i) design$stages[[i]]$draw_spec$method,
      character(1)
    )
    abort_samplyr(
      c(
        "Cannot export an occasion of a master drawn with
         method{?s} {.val {methods}}.",
        "i" = "No linearization variance estimator is available for this
               method and its declared constraints, at either phase.",
        "i" = "Export the master itself with
               {.code as_svrepdesign(type = \"subbootstrap\")} for a
               bootstrap approximation of its own variance."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }

  if (identical(fpc$scale, "count")) {
    return(invisible(NULL))
  }

  methods <- vapply(
    stages_executed,
    function(i) design$stages[[i]]$draw_spec$method,
    character(1)
  )
  abort_samplyr(
    c(
      "Cannot export an occasion of a master drawn with
       method{?s} {.val {unique(methods)}}.",
      "x" = "{.fn survey::twophase} takes no {.arg pps} specification at
             phase 1, so the master's unequal inclusion probabilities have no
             exact treatment there.",
      "i" = "The activation weights in {.field .weight} are exact and
             estimate totals correctly; it is the variance that has no exact
             form.",
      "i" = "Export the master itself for its own exact variance:
             {.code as_svydesign(master)}."
    ),
    class = "samplyr_error_occasion_phase1_pps",
    call = call
  )
}

#' Can a phase's inclusion probabilities be read off its correction?
#'
#' [survey::twophase()] derives each phase's weights from its finite
#' population correction when no probability is given, so the correction has
#' to state every stage's probability. It does not when a stage contributed no
#' term, which is what an unclustered stage does at a phase (it carries no
#' identifier there), and it does not when a term is infinite: a later
#' unsupported stage on the count scale, and an equal-probability stage with
#' no recorded population count. In both cases the phase's own weight is the
#' exact probability and is passed instead. A with-replacement stage states
#' it only when it took nothing but certainty units, which
#' `survey_fpc_info()` writes as a sampling fraction of one. Otherwise its
#' term is infinite on the count scale, and on the fraction scale a zero
#' for each random hit, which survey reads as a probability of zero and
#' cannot derive a weight from.
#' @param scale The phase's FPC scale from `survey_fpc_info()`.
#' @param certain_wr The with-replacement stages at which the phase took only
#'   certainty units, from `phase_wr_stages_certain()`.
#' @noRd
spec_fpc_states_probabilities <- function(
  spec,
  id_stage_indices,
  scale,
  certain_wr = integer(0)
) {
  # A lone element stage contributes one probability term.
  covered <- if (length(id_stage_indices) == 0) {
    spec$stages[1]
  } else {
    id_stage_indices
  }
  if (length(covered) != length(spec$stages)) {
    return(FALSE)
  }
  on_count <- identical(scale, "count")
  all(vapply(
    covered,
    function(stage_idx) {
      entry <- spec$stage[[as.character(stage_idx)]]
      switch(
        entry$kind,
        wr = stage_idx %in% certain_wr,
        unsupported = stage_idx == spec$stages[1] || !on_count,
        equal_wor = !on_count || !is_null(entry$pop_count),
        TRUE
      )
    },
    logical(1)
  ))
}

#' The `method = "full"` covariance needs one probability per stage
#'
#' Shared with the generic two-phase path: a single overall probability makes
#' survey fail inside covariance construction rather than report anything.
#' @noRd
check_twophase_stage_probs <- function(
  n_id_stages,
  use_weights,
  fpc_covers_stages,
  call = caller_env()
) {
  if (use_weights || fpc_covers_stages || n_id_stages <= 1) {
    return(invisible(NULL))
  }
  abort_problem(twophase_stage_probs_problem(n_id_stages), call = call)
}

#' @noRd
twophase_stage_probs_problem <- function(n_id_stages) {
  problem(
    "samplyr_error_twophase_stage_probs",
    c(
      "This two-phase design cannot be exported with
       {.code method = \"full\"}.",
      "x" = "It has {n_id_stages} identifier stages but no finite
             population correction to derive their per-stage
             probabilities from.",
      "i" = "{.code method = \"simple\"} and {.code \"approx\"} use the
             design weights directly. They suit a phase 2 that takes whole
             phase-1 units or rows, and overstate the variance when phase 2
             subsamples inside the units phase 1 selected
             ({.code samplyr_warning_twophase_approx})."
    ),
    note = "The full two-phase covariance needs a probability for each
     identifier stage, and no finite population correction states them.
     `method = \"simple\"` or `\"approx\"` use the weights instead, and
     overstate the variance when phase 2 subsamples inside the units phase 1
     selected",
    decided_by = "frame"
  )
}

#' Export a materialized occasion through survey::twophase()
#' @noRd
build_activation_twophase <- function(
  x,
  prev_phase,
  method,
  dots,
  call = caller_env()
) {
  rlang::local_error_call(call)
  master <- prev_phase$sample
  design1 <- prev_phase$design %||% get_design(master)
  stages1 <- prev_phase$stages %||% get_stages_executed(master)

  # Identity activation has no second-phase variance.
  if (
    is_null(sample_panel_record(x)) ||
      activation_is_identity(sample_occasion(x))
  ) {
    return(build_singlephase_svydesign(
      x,
      dots = dots,
      nest = TRUE,
      relax_pps_for_bootstrap = FALSE
    ))
  }

  check_occasion_master_identity(sample_occasion(x), master, call = call)
  # A unit the master lost is a zero row of phase 1.
  df1 <- export_rows(master, design1, stages1, call = call)

  # Copy measurements first so their names join collision avoidance.
  carried <- setdiff(names(x), protected_sample_cols(df1, design1, stages1))
  if (length(carried) > 0) {
    at <- match(df1$.sample_id, x$.sample_id)
    for (nm in carried) {
      value <- as.data.frame(x)[[nm]][at]
      # Master rows outside the occasion keep their own values.
      df1[[nm]] <- if (nm %in% names(df1)) {
        fill_outside_phase2(value, df1[[nm]], is.na(at))
      } else {
        value
      }
    }
  }

  spec1 <- export_stage_spec(df1, design1, stages1, phase = 1L)
  id_info <- spec_survey_ids(
    spec1,
    df1,
    synthesize_unclustered = TRUE,
    prefix = "p1_",
    call = call
  )
  df1 <- id_info$df
  strata1 <- spec_survey_strata(
    spec1,
    df1,
    id_stage_indices = id_info$stage_indices,
    prefix = "p1_"
  )
  df1 <- strata1$df
  fpc1 <- survey_fpc_info(df1, design1, stages1, id_info$stage_indices)
  df1 <- fpc1$df

  check_activation_phase1_supported(design1, stages1, fpc1, call = call)

  phase2 <- activation_phase2_columns(df1, x, call = call)
  df1 <- phase2$df
  cols <- phase2$cols

  check_twophase_phase2_family(NULL, dots[["pps"]], call = call)
  pps_arg <- NULL
  dots[["pps"]] <- NULL

  use_weights <- !is_null(method) && method %in% c("approx", "simple")
  n_id_stages <- max(length(id_info$id_vars), 1L)
  # Phase 2 always states its correction, so only the master can fail to.
  fpc_covers_stages <- spec_fpc_states_probabilities(
    spec1,
    id_info$stage_indices,
    fpc1$scale
  )
  check_twophase_stage_probs(
    n_id_stages,
    use_weights,
    fpc_covers_stages,
    call = call
  )

  probs_arg <- if (use_weights || fpc_covers_stages) {
    NULL
  } else {
    list(
      survey_formula_from_vars(cols$prob1),
      survey_formula_from_vars(cols$prob)
    )
  }
  weights_arg <- if (use_weights) {
    list(
      stats::as.formula("~.weight"),
      survey_formula_from_vars(cols$weight)
    )
  } else {
    NULL
  }

  args <- c(
    list(
      id = list(
        survey_ids_formula(id_info$id_vars),
        survey_formula_from_vars(cols$unit)
      ),
      strata = list(
        strata1$formula,
        survey_formula_from_vars(cols$block)
      ),
      probs = probs_arg,
      weights = weights_arg,
      fpc = list(fpc1$formula, survey_formula_from_vars(cols$block_n)),
      subset = survey_formula_from_vars(cols$active),
      data = df1,
      method = method,
      pps = pps_arg
    ),
    dots
  )
  survey_twophase(args, call = call)
}

#' Rows of the stage-1 units taken whole with nothing drawn inside
#'
#' Clusters with no later stage, and elements. Each is the same in every
#' sample, so an export by ultimate clusters makes it a census stratum.
#' @noRd
census_rows <- function(df, design, stages, entry, flag_only_stage = NULL) {
  stage1_sure_rows(df, design, stages, flag_only_stage) &
    !self_representing_rows(df, design, stages, entry, flag_only_stage)
}

#' Rows of the stage-1 clusters an export treats as self-representing
#'
#' Clusters taken whole, when a later stage was drawn inside them.
#' @noRd
self_representing_rows <- function(
  df,
  design,
  stages,
  entry,
  flag_only_stage = NULL
) {
  if (length(stages) < 2L || !identical(entry$unit$kind, "cluster")) {
    return(rep(FALSE, nrow(df)))
  }
  stage1_sure_rows(df, design, stages, flag_only_stage)
}

#' Make the self-representing stage-1 clusters strata of their own
#'
#' Their units of the next stage become the clusters. A row that names no
#' such unit, as a row added for a reserve pool, is a unit apart.
#' @return list(df, entry, vars, sure), with the stratum column added to
#'   `vars` and `sure` flagging the self-representing rows.
#' @noRd
self_represent <- function(
  df,
  entry,
  vars,
  design,
  stages,
  flag_only_stage = NULL
) {
  sure <- self_representing_rows(df, design, stages, entry, flag_only_stage)
  if (!any(sure)) {
    return(list(df = df, entry = entry, vars = vars, sure = sure))
  }
  later <- reserve_primary_vars(design, stages[2], df)
  below <- if (length(later) > 0L) df[later] else df[".sample_id"]
  below <- vctrs::vec_slice(below, sure)
  lone <- vctrs::vec_detect_missing(below)
  below$.lone <- ifelse(lone, seq_along(lone), 0L)
  below$.unit <- entry$unit$id[sure]
  sure_col <- free_name(names(df), ".self_representing")
  df[[sure_col]] <- ifelse(sure, entry$unit$id, 0L)
  entry$unit$id[sure] <- max(entry$unit$id) + vctrs::vec_group_id(below)
  list(df = df, entry = entry, vars = c(vars, sure_col), sure = sure)
}

#' Export a materialized occasion as one phase, by ultimate clusters
#'
#' The occasion's stage-1 units are the clusters and the master's stage-1
#' stratification variables the strata, with the activation weights and no
#' finite population correction. Later stages and the activation are carried
#' in the unit totals, so the master's stage-1 method does not enter. A
#' window of occasions also stratifies by quota block and by the occasions a
#' unit is active at, the second-phase strata (`window_variance_cells()`),
#' pools the units left alone (`pool_window_lone()`), and is calibrated for
#' ratio residuals (`window_ratio_spec()`).
#' Leaving the number of occasions in the spread between units overstated
#' the variance by half under probabilities proportional to size, leaving
#' which occasions they are overstated it whenever the outcome changes
#' between occasions, and leaving the block overstated it by up to four
#' times when a stratum's units fill its blocks unevenly. Zones,
#' variance pairs and take-all strata are left out, since activation leaves
#' most of them with one unit or none. Without a correction no other stratum
#' is excused as a census.
#'
#' A stage-1 cluster taken with certainty is self-representing: a stratum of
#' its own whose clusters are its units of the next stage. Folded into its
#' stratum, its total was read as a draw among the others, and a window gave
#' it a stratum of one. In a simulation of one certainty EA among twelve,
#' the estimated variance of a two-occasion window fell from 5.7 times the true
#' variance (under `survey.lonely.psu = "adjust"`) to 1.6, and of a single
#' occasion from 1.7 to 1.1.
#'
#' A unit taken with certainty and nothing drawn inside it, a cluster with
#' no later stage or an element, is the same in every sample. It is a
#' census stratum of its own, with a correction of one unit out of one, and
#' the other strata take none. Left in its stratum, its total was read as a
#' draw among the others, which nearly doubled the standard error of a test
#' occasion, and a window gave it a stratum of one, on which survey stopped.
#' @noRd
build_activation_ultimate_cluster <- function(
  x,
  prev_phase,
  nest,
  dots,
  check_lonely = TRUE,
  with_spec = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  # A record this samplyr cannot read may not have made these weights.
  prepare_panel_record(
    sample_panel_record(x),
    "A survey export",
    call = call
  )
  design <- prev_phase$design %||% get_design(prev_phase$sample)
  stages <- prev_phase$stages %||% get_stages_executed(prev_phase$sample)
  # A unit the master lost has a zero total in the occasions that activate it.
  df <- occasion_export_rows(x, prev_phase$sample, design, stages, call = call)
  spec <- export_stage_spec(df, design, stages[1])
  entry <- spec$stage[[1]]
  # A window repeats a unit over its occasions, and the unit is the cluster.
  if (identical(entry$unit$kind, "element") && is_occasion_window(x)) {
    entry$unit <- list(
      kind = "cluster",
      source = ".sample_id",
      id = vctrs::vec_group_id(df$.sample_id)
    )
  }
  vars <- design$stages[[stages[1]]]$strata$vars %||% character(0)
  # A unit taken with certainty does not vary between samples, only its
  # next-stage units do. It is a stratum of its own, and they its clusters.
  record <- sample_panel_record(x)
  rotated <- record$assignment_stage %||% 1L
  # Under subrounds a certainty unit of the rotated stage is visited in one
  # subround only, so in an occasion it is a draw of its pool.
  assigned <- identical(record$certainty, "assigned") &&
    as.integer(stages[1]) %in% as.integer(rotated)
  block_n <- NULL
  if (assigned) {
    census <- rep(FALSE, nrow(df))
    sure <- list(df = df, entry = entry, vars = vars, sure = census)
    # A master that took every unit has no selection variance. An occasion
    # of it draws each quota block's units without replacement.
    blocks <- census_master_blocks(
      x,
      prev_phase,
      df,
      design,
      stages,
      call = call
    )
    if (!is_null(blocks)) {
      block_col <- free_name(names(df), ".quota_block")
      sure$df[[block_col]] <- blocks$block
      # A block that is its whole stratum leaves the strata as they are.
      split <- vctrs::vec_unique_count(sure$df[c(vars, block_col)]) >
        vctrs::vec_unique_count(sure$df[vars])
      if (split) {
        sure$vars <- c(vars, block_col)
      }
      block_n <- blocks$n
    }
  } else {
    census <- census_rows(df, design, stages, entry, flag_only_stage = rotated)
    sure <- self_represent(
      df,
      entry,
      vars,
      design,
      stages,
      flag_only_stage = rotated
    )
  }
  df <- sure$df
  entry <- sure$entry
  vars <- sure$vars
  # One with nothing drawn inside it is the same in every sample, a census
  # stratum of its own.
  if (any(census)) {
    census_col <- free_name(names(df), ".census")
    df[[census_col]] <- ifelse(census, entry$unit$id, 0L)
    vars <- c(vars, census_col)
  }
  design_vars <- vars
  # The quota blocks are second-phase strata, and their quotas fix how many
  # units share each set of occasions.
  if (is_occasion_window(x)) {
    cell_col <- free_name(names(df), ".window_cell")
    df[[cell_col]] <- window_variance_cells(
      df,
      entry$unit$id,
      x,
      call = call
    )
    own_cell <- df[[cell_col]]
    own_cell[attr(own_cell, "fallback")] <- NA
    attr(df[[cell_col]], "fallback") <- NULL
    vars <- c(vars, cell_col)
    # Units the split leaves alone share one stratum, the collapsed strata
    # whose ratio residuals the calibration below gives.
    pooled <- pool_window_lone(
      df,
      vars,
      design_vars,
      entry$unit$id,
      drawn = !census & !sure$sure
    )
    if (!is_null(pooled)) {
      df[[cell_col]] <- pooled
      vars <- cell_col
    }
  }
  entry$strata <- list(
    user = vars,
    certainty = NULL,
    id = if (length(vars) > 0L) group_ids(df, vars)
  )
  entry$prob <- NULL
  spec$stage[[1]] <- entry

  id_info <- spec_survey_ids(spec, df, call = call)
  df <- id_info$df
  n_units <- if (length(id_info$id_vars) > 0L) {
    vctrs::vec_unique_count(df[[id_info$id_vars[1]]])
  } else {
    nrow(df)
  }
  if (n_units < 2L) {
    occasions <- sample_occasion_phrase(x)
    abort_samplyr(
      c(
        "The sample of {occasions} holds a single primary unit.",
        "x" = "A variance compares primary units, and {.pkg survey} refuses
               a design with only one.",
        "i" = "The weights in {.field .weight} are exact. For a variance,
               an occasion needs at least two primary units."
      ),
      class = "samplyr_error_occasion_one_unit",
      call = call
    )
  }
  strata <- spec_survey_strata(
    spec,
    df,
    id_stage_indices = id_info$stage_indices
  )
  df <- strata$df
  if (check_lonely) {
    # A census stratum of one unit is no lonely stratum.
    checked <- spec
    checked$stage[[1]]$census_rows <- census
    # The strata the window's split by occasions leaves with one unit.
    split <- 0L
    if (is_occasion_window(x)) {
      unsplit <- checked
      unsplit$stage[[1]]$strata$id <- if (length(design_vars) > 0L) {
        group_ids(df, design_vars)
      }
      split <- sum(spec_singletons(checked, id_info$stage_indices)) -
        sum(spec_singletons(unsplit, id_info$stage_indices))
    }
    warn_lonely_strata(
      checked,
      design,
      id_info$stage_indices,
      window_split = split,
      declare_hint = FALSE,
      call = call
    )
  }

  args <- c(
    list(
      ids = survey_ids_formula(id_info$id_vars),
      strata = strata$formula,
      weights = stats::as.formula("~.weight"),
      data = df,
      nest = nest
    ),
    dots
  )
  # The other strata take no correction.
  if (any(census)) {
    fpc_col <- free_name(names(df), ".fpc_census")
    args$data[[fpc_col]] <- ifelse(census, 1, Inf)
    args$fpc <- stats::as.formula(paste0("~", fpc_col))
  }
  # A quota block of a census master holds that many units.
  if (!is_null(block_n)) {
    fpc_col <- free_name(names(df), ".fpc_block")
    args$data[[fpc_col]] <- block_n
    args$fpc <- stats::as.formula(paste0("~", fpc_col))
  }
  result <- survey_svydesign(args)
  # A primary unit not rotated has no activation multiplier to adjust for.
  ratio <- if (
    is_occasion_window(x) &&
      as.integer(stages[1]) %in% as.integer(rotated)
  ) {
    window_ratio_spec(
      result,
      sample_occasion(x)$source_weights %||%
        as.data.frame(prev_phase$sample)[c(".sample_id", ".weight")],
      cells = own_cell
    )
  }
  if (with_spec) {
    spec$stage[[1]]$certainty <- census
    return(list(design = result, spec = spec, ratio = ratio))
  }
  apply_window_ratio(result, ratio)
}

#' The quota blocks of an occasion of a census master
#'
#' A one-stage master that took every unit varies only by its activation,
#' and an occasion that rotates its units draws, within each quota block,
#' the block's quota of units without replacement. The block is then a
#' stratum and its size the population correction, which gives the
#' variance of the occasion exactly. A window, or a master with a stage
#' drawn inside its units, varies otherwise and keeps the ultimate-cluster
#' reading.
#' @return `NULL`, or a list of the `block` of each row of `df` and the
#'   block's size `n` in units.
#' @noRd
census_master_blocks <- function(
  x,
  prev_phase,
  df,
  design,
  stages,
  call = caller_env()
) {
  if (
    length(stages) != 1L || length(design$stages) != 1L || is_occasion_window(x)
  ) {
    return(NULL)
  }
  master <- as.data.frame(prev_phase$sample)
  if (nrow(master) == 0L || !all(stage1_sure_rows(master, design, stages))) {
    return(NULL)
  }
  at <- match(df$.sample_id, master$.sample_id)
  if (anyNA(at)) {
    return(NULL)
  }
  activation <- activation_phase2_columns(master, x, call = call)
  list(
    block = activation$df[[activation$cols$block]][at],
    n = activation$df[[activation$cols$block_n]][at]
  )
}

#' Replicate weights for an occasion, from its ultimate-cluster design
#'
#' Every type resamples the occasion's primary units within the master's
#' stage-1 strata. The systematic stages named are the master's, as for any
#' generic replicate weights. A census stratum keeps its weight in every
#' replicate, as it does in the master's.
#' @noRd
build_activation_ultimate_svrep <- function(
  x,
  prev_phase,
  type,
  systematic_variance,
  ...,
  call = caller_env()
) {
  rlang::local_error_call(call)
  design <- prev_phase$design %||% get_design(prev_phase$sample)
  stages <- prev_phase$stages %||% get_stages_executed(prev_phase$sample)
  systematic_stages <- systematic_approximated_stages(
    design,
    stages,
    occasion_export_rows(
      x,
      prev_phase$sample,
      design,
      stages,
      notify = FALSE,
      call = call
    ),
    sample = prev_phase$sample
  )
  check_systematic_variance(
    systematic_stages,
    systematic_variance,
    approximation = "generic_replicates",
    fn_name = "as_svrepdesign",
    call = call
  )
  built <- build_activation_ultimate_cluster(
    x,
    prev_phase = prev_phase,
    nest = TRUE,
    dots = list(),
    check_lonely = FALSE,
    with_spec = TRUE,
    call = call
  )
  svy <- built$design
  # A window's replicates are calibrated like its linearized design, and
  # empty units weigh their stand-in in the replicates the calibration reads.
  if (!is_null(built$ratio)) {
    svy$variables <- cbind(svy$variables, built$ratio$columns)
    svy <- with_stand_in(svy, built$ratio)
  }
  result <- tryCatch(
    apply_window_ratio(
      if (
        any(built$spec$stage[[1]]$certainty) &&
          needs_first_stage_rebuild(built$spec, type)
      ) {
        warn_certainty_lower_wr(
          svrep_from_first_stage(svy, built$spec, type, ...),
          type,
          "{.fn as_svydesign} gives the linearization variance."
        )
      } else {
        survey::as.svrepdesign(design = svy, type = type, ...)
      },
      built$ratio
    ),
    error = function(e) {
      abort_svrep_conversion_failed(e, call)
    }
  )
  record_systematic_variance(
    result,
    systematic_stages,
    systematic_variance,
    "generic_replicates"
  )
}

#' Which export a materialized occasion takes
#'
#' An activation that keeps every unit is the master's own design. Any
#' other occasion is exported by ultimate clusters, unless `method` asks for
#' [survey::twophase()].
#' @return `NULL` for a sample that is not an occasion, otherwise `"identity"`,
#'   `"ultimate_cluster"` or `"twophase"`.
#' @noRd
occasion_export_route <- function(x, phase_info, method = NULL) {
  if (!survey_is_activation(phase_info)) {
    return(NULL)
  }
  if (is_occasion_window(x)) {
    return("ultimate_cluster")
  }
  if (
    is_null(sample_panel_record(x)) ||
      activation_is_identity(sample_occasion(x))
  ) {
    return("identity")
  }
  if (is_null(method)) "ultimate_cluster" else "twophase"
}

#' An occasion's rows for export, with the zero rows its activation keeps
#'
#' A primary unit the master found empty is a zero row of every occasion that
#' activates it, once for each occasion of a window at which its panel is
#' active, as a unit with rows would be. `notify = FALSE` leaves the warning
#' to the call that builds the export.
#' @noRd
occasion_export_rows <- function(
  x,
  master,
  design,
  stages,
  notify = TRUE,
  call = caller_env()
) {
  df <- as.data.frame(x)
  # Refuses a unit of the master whose record keeps no row.
  export_rows(master, design, stages, notify = FALSE, call = call)
  records <- export_empty_records(master, design, stages, vanished = TRUE)
  if (length(records) == 0L) {
    return(df)
  }
  record <- prepare_panel_record(
    sample_panel_record(x),
    "A survey export",
    call = call
  )
  occasions <- sample_occasion(x)$occasion
  kept <- lapply(records, function(r) {
    zero <- empty_unit_rows(df, r, stages)
    parts <- lapply(occasions, function(w) {
      active <- record$schedule$panel[
        record$schedule$occasion == w & record$schedule$active
      ]
      on <- activate_panels(
        zero,
        record,
        active,
        allow_empty = TRUE,
        call = call
      )
      rows <- vctrs::vec_slice(zero, on$keep)
      if (".period" %in% names(rows)) {
        pairs <- grid_pairs(record$schedule)
        rows$.period <- vctrs::vec_cast(
          rep(pairs$period[w], nrow(rows)),
          df$.period
        )
        rows$.subround <- vctrs::vec_cast(
          rep(pairs$subround[w], nrow(rows)),
          df$.subround
        )
      }
      if (".visit" %in% names(rows)) {
        rows$.visit <- vctrs::vec_cast(
          occasion_row_visits(
            record$schedule,
            rows$.panel,
            w,
            on$permanent[on$keep]
          ),
          df$.visit
        )
      }
      rows
    })
    r$rows <- vctrs::vec_rbind(!!!parts)
    r
  })
  kept <- Filter(function(r) nrow(r$rows) > 0L, kept)
  if (length(kept) == 0L) {
    return(df)
  }
  if (notify) {
    warn_export_empty_units(kept, design, call = call)
  }
  vctrs::vec_rbind(df, !!!lapply(kept, function(r) r$rows))
}
