## Export of an occasion

# An occasion is a two-phase sample. Its activation identifiers, strata, and counts
# come from the frozen assignment. Each block activates its quota by SRSWOR.

#' An occasion must include the master it was activated from
#'
#' [survey::twophase()] builds the first-phase design from every phase-1 row
#' and marks the active ones with `subset`, so the master's rows are required
#' and the units the occasion did not keep cannot be reconstructed. Every
#' export route checks the link through `survey_validate_phase_support()`.
#' Without it, a replicate route would export the occasion as a single-phase
#' sample, and the variance would exclude the activation.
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
      "{.fn {fn_name}} requires the master from which this occasion was
       activated.",
      "x" = "This sample contains {sample_occasion_phrase(x)}, without a link
             to its master.",
      "i" = "The master is the first phase of the export. Build the occasion
             again from the master:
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
#' whose units have unequal inclusion probabilities has no exact
#' linearization there. Dropping the specification would return the
#' with-replacement approximation without a warning.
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
        "An occasion of a master drawn with method{?s} {.val {methods}} cannot
         be exported by linearization.",
        "i" = "No linearization variance estimator is available for this
               method and its declared constraints, at either phase.",
        "i" = "For a bootstrap approximation of the variance of the master, use
               {.code as_svrepdesign(master, type = \"subbootstrap\")}."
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
  poisson <- is_poisson_stage(design, stages_executed[1])
  abort_samplyr(
    c(
      "An occasion of a master drawn with method{?s} {.val {unique(methods)}}
       cannot be exported as two phases.",
      "x" = "{.fn survey::twophase} reads the inclusion probabilities of
             phase 1 from a finite population correction given as population
             counts, which requires every stage of the master to be drawn with
             equal probabilities and a fixed sample size.",
      "i" = "Only the variance is affected, and the weights in {.field .weight}
             are unchanged.",
      "i" = if (poisson) {
        "Use {.code as_svrepdesign(x, type = \"gen_boot\")}, which replicates
         the Poisson stage and the activation."
      } else {
        "Omit {.arg method} for the export by ultimate clusters, or export the
         master with {.code as_svydesign(master)}."
      }
    ),
    class = "samplyr_error_occasion_phase1_pps",
    call = call
  )
}

#' Can a phase's inclusion probabilities be read off its correction?
#'
#' [survey::twophase()] derives each phase's weights from its finite population
#' correction when no probability is given, so the correction has to state every
#' stage's probability. It does not when a stage contributed no term, as an
#' unclustered stage does at a phase (it has no identifier there), and it does
#' not when a term is infinite: a later unsupported stage on the count scale,
#' and an equal-probability stage with no recorded population count. In both
#' cases the export passes the phase's probabilities explicitly, as
#' probabilities with the full method and as weights with the simple and
#' approximate methods. The correction of a with-replacement stage states the
#' probability only when all units selected at the stage are certainty units,
#' which `survey_fpc_info()` writes as a sampling fraction of one. Otherwise its
#' term is infinite on the count scale, and on the fraction scale a zero for
#' each random hit, which survey reads as a probability of zero and cannot
#' derive a weight from.
#' @param scale The phase's FPC scale from `survey_fpc_info()`.
#' @param certain_wr The with-replacement stages at which the phase selected
#'   only certainty units, from `phase_wr_stages_certain()`.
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
      "x" = "It has {n_id_stages} identifier stages, and no finite population
             correction from which the probability of each stage can be
             derived.",
      "i" = "{.code method = \"simple\"} and {.code \"approx\"} use the design
             weights. They apply to a phase 2 of whole phase-1 units or rows,
             and overstate the variance when phase 2 is drawn within the
             phase-1 units."
    ),
    note = "The full two-phase covariance requires a probability for each
     identifier stage, and no finite population correction states them.
     `method = \"simple\"` or `\"approx\"` use the weights instead, and
     overstate the variance when phase 2 is drawn within the phase-1
     units",
    determined_by = "frame"
  )
}

#' Export an occasion through survey::twophase()
#' @noRd
build_activation_twophase <- function(
  x,
  prev_phase,
  method,
  dots,
  every_level = FALSE,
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
      relax_pps_for_bootstrap = FALSE,
      every_level = every_level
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

#' Rows of the stage-1 certainty units with no later stage selected inside
#'
#' Clusters with no later stage, and elements. Each is the same in every
#' sample, so an export by ultimate clusters makes it a census stratum.
#' @noRd
census_rows <- function(df, design, stages, entry, flag_only_stage = NULL) {
  stage1_sure_rows(df, design, stages, flag_only_stage) &
    !self_representing_rows(df, design, stages, entry, flag_only_stage)
}

#' Rows of the stage-1 clusters exported as self-representing
#'
#' Clusters selected with certainty, inside which a later stage was selected.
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

#' Make each self-representing stage-1 cluster a separate stratum
#'
#' The stratum is crossed with the strata of the next stage, and the units of
#' that stage become the clusters, as in `stage_export_units()`. A row that
#' identifies no such unit, as a row added for a reserve pool, is a separate
#' unit. A stratum in which every later stage selected all its units is the
#' same in every sample and is returned as a census.
#' @param placeholder_from The stage from which each row is a placeholder,
#'   `NA` for a row of the sample.
#' @param assigned Are the certainty units of the `flag_only_stage` stages
#'   visited in one subround only?
#' @param whole Rows whose pool of the next stage was worked in full.
#' @return list(df, entry, vars, sure, split, census), with the stratum
#'   columns added to `vars`. `sure` flags the self-representing rows, `split`
#'   those whose next-stage units are clusters and `census` the others.
#' @noRd
self_represent <- function(
  df,
  entry,
  vars,
  design,
  stages,
  flag_only_stage = NULL,
  placeholder_from = rep(NA_integer_, nrow(df)),
  assigned = FALSE,
  whole = rep(FALSE, nrow(df))
) {
  sure <- self_representing_rows(df, design, stages, entry, flag_only_stage)
  none <- rep(FALSE, nrow(df))
  if (!any(sure)) {
    return(list(
      df = df,
      entry = entry,
      vars = vars,
      sure = sure,
      split = none,
      census = none
    ))
  }
  later <- reserve_primary_vars(design, stages[2], df)
  below <- if (length(later) > 0L) df[later] else df[".sample_id"]
  lone <- vctrs::vec_detect_missing(below)
  below$.lone <- ifelse(lone, seq_along(lone), 0L)
  below$.unit <- entry$unit$id
  lower <- ultimate_lower_entries(
    df,
    design,
    stages[-1L],
    flag_only_stage = flag_only_stage,
    placeholder_from = placeholder_from,
    assigned = assigned,
    whole = whole
  )
  lower[[1L]]$unit$id <- as.integer(vctrs::vec_group_id(below))
  parent <- entry$unit$id
  sub <- certainty_substage_split(
    df = df,
    parent_label = as.character(parent),
    parent_id = parent,
    sure = sure,
    lower_entries = lower
  )
  sure_col <- free_name(names(df), ".self_representing")
  df[[sure_col]] <- ifelse(sure, parent, 0L)
  vars <- c(vars, sure_col)
  cell <- sub$split | sub$cell_census
  if (
    vctrs::vec_unique_count(sub$cell_id[cell]) >
      vctrs::vec_unique_count(parent[cell])
  ) {
    cell_col <- free_name(names(df), ".self_representing_stratum")
    df[[cell_col]] <- ifelse(cell, sub$cell_id, 0L)
    vars <- c(vars, cell_col)
  }
  top <- max(parent)
  entry$unit$id[sub$split] <- top +
    as.integer(vctrs::vec_group_id(vctrs::vec_slice(below, sub$split)))
  top <- max(entry$unit$id)
  entry$unit$id[sub$cell_census] <- top + sub$cell_id[sub$cell_census]
  list(
    df = df,
    entry = entry,
    vars = vars,
    sure = sure,
    split = sub$split,
    census = sub$census
  )
}

#' The stages below a self-representing cluster, with their certain units
#'
#' A unit of these stages is certain as in `stage1_sure_rows()`: by its
#' recorded flag, or by a probability of 1 where the stage's weight gives its
#' probability. A placeholder row is certain from its stage on.
#' @noRd
ultimate_lower_entries <- function(
  df,
  design,
  stages,
  flag_only_stage,
  placeholder_from,
  assigned,
  whole
) {
  flags <- intersect(stage_column("certainty", stages), names(df))
  df[flags] <- lapply(df[flags], function(flag) flag %in% TRUE)
  entries <- export_stage_spec(df, design, stages)$stage
  entries <- lapply(entries, function(e) {
    certain <- e$certainty %||% rep(FALSE, nrow(df))
    if (e$stage %in% as.integer(flag_only_stage)) {
      e$prob <- NULL
      certain <- certain & !assigned
    }
    if (!is_null(e$prob)) {
      e$prob[is.na(e$prob)] <- 0
    }
    e$certainty <- certain | placeholder_from %in% seq_len(e$stage)
    e
  })
  entries[[1L]]$certainty <- entries[[1L]]$certainty | whole
  entries
}

#' Export an occasion as one phase, by ultimate clusters
#'
#' The occasion's stage-1 units are the clusters and the master's stage-1
#' stratification variables the strata, with the activation weights and no
#' finite population correction. The unit totals include later stages and the
#' activation, so the master's stage-1 method does not enter. For a window of
#' occasions, the strata are also split by quota block and by the occasions
#' at which a unit is active, which are the second-phase strata
#' (`window_variance_cells()`). Units left alone in a stratum are collapsed
#' (`pool_window_lone()`), and the weights are calibrated for ratio residuals
#' (`window_ratio_spec()`). Without these strata the variance is overstated
#' when the number of active occasions varies between units, when the outcome
#' changes between occasions, and when the units of a stratum fill its blocks
#' unevenly. Zones, variance pairs and take-all strata are not used, because
#' after activation most of them contain one unit or none. Without a finite
#' population correction, no other stratum is treated as a census.
#'
#' A stage-1 cluster selected with certainty is self-representing. It is a
#' separate stratum, whose clusters are its units of the next stage. Left in
#' its design stratum, its total would be treated as one draw among the
#' others.
#'
#' A certainty unit with no later stage selected inside it, a cluster with no
#' later stage or an element, is the same in every sample. It is a separate
#' census stratum, with a correction of one unit out of one, and the other
#' strata have no correction.
#' @noRd
build_activation_ultimate_cluster <- function(
  x,
  prev_phase,
  nest,
  dots,
  check_lonely = TRUE,
  with_spec = FALSE,
  every_level = FALSE,
  below_certain = FALSE,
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
  df <- occasion_export_rows(
    x,
    prev_phase$sample,
    design,
    stages,
    every_level = every_level,
    below_certain = below_certain,
    call = call
  )
  master <- as.data.frame(prev_phase$sample)
  if (!all(stage1_sure_rows(master, design, stages))) {
    check_occasion_poisson(x, design, stages[1], call = call)
  }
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
  # A certainty unit is fixed across samples, and only its next-stage units
  # vary. It becomes a separate stratum with those units as its clusters.
  record <- sample_panel_record(x)
  rotated <- record$assignment_stage %||% 1L
  # Under subrounds a certainty unit of the rotated stage is visited in one
  # subround only, so in an occasion it is a draw of its pool.
  assigned <- certainty_assigned(record, stages[1])
  block_n <- NULL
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
  if (assigned || !is_null(blocks)) {
    census <- rep(FALSE, nrow(df))
    sure <- list(
      df = df,
      entry = entry,
      vars = vars,
      sure = census,
      split = census,
      census = census
    )
    if (!is_null(blocks)) {
      block_col <- free_name(names(df), ".quota_block")
      sure$df[[block_col]] <- blocks$block
      # A block that equals its stratum does not change the strata.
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
      flag_only_stage = rotated,
      placeholder_from = attr(df, "zero_from") %||% rep(NA_integer_, nrow(df)),
      assigned = identical(record$certainty, "assigned")
    )
    census <- census | sure$census
  }
  df <- sure$df
  entry <- sure$entry
  vars <- sure$vars
  if (any(sure$split)) {
    check_occasion_poisson(x, design, stages[2], call = call)
  }
  # A certainty unit with nothing selected inside it is fixed across samples
  # and forms a separate census stratum.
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
    # Units alone in their stratum after the split are collapsed into one
    # stratum. The calibration below computes their ratio residuals.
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
        "The sample of {occasions} has a single primary unit.",
        "x" = "No variance can be estimated from one primary unit, and {.pkg
               survey} requires at least two.",
        "i" = "Only the variance is affected, and the weights in {.field
               .weight} are unchanged."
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
    # Strata with one unit after the split by occasions.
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
    if (!every_level && !below_certain) {
      warn_certain_empty_units(
        x,
        design,
        stages,
        rows = occasion_export_rows(
          x,
          prev_phase$sample,
          design,
          stages,
          below_certain = TRUE,
          notify = FALSE,
          call = call
        ),
        flag_only_stage = rotated,
        call = call
      )
    }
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
  # The other strata have no correction.
  if (any(census)) {
    fpc_col <- free_name(names(df), ".fpc_census")
    args$data[[fpc_col]] <- ifelse(census, 1, Inf)
    args$fpc <- stats::as.formula(paste0("~", fpc_col))
  }
  # A quota block of a census master contains `block_n` units.
  if (!is_null(block_n)) {
    fpc_col <- free_name(names(df), ".fpc_block")
    args$data[[fpc_col]] <- block_n
    args$fpc <- stats::as.formula(paste0("~", fpc_col))
  }
  # The ratio calibration of a window reads columns `variables` can leave out.
  variables <- if (is_occasion_window(x)) args$variables
  if (!is_null(variables)) {
    args$variables <- NULL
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
  result <- apply_window_ratio(result, ratio)
  result$variables <- survey_variables(variables, result$variables, call = call)
  result
}

#' Stop with an error for an occasion whose ultimate clusters are the units of
#' a Poisson stage
#'
#' The number of those units is random, and the variance with replacement
#' omits that part. A master whose primary units are all certain has none.
#' @noRd
check_occasion_poisson <- function(x, design, stage, call = caller_env()) {
  if (!is_poisson_stage(design, stage)) {
    return(invisible(NULL))
  }
  window <- is_occasion_window(x)
  abort_samplyr(
    c(
      "This sample contains {sample_occasion_phrase(x)}, and its export by
       ultimate clusters requires primary units drawn with a fixed sample
       size.",
      "x" = "The sample size of {stage_token(design, stage)} of the master, a
             Poisson stage, is random, and the variance would omit its
             variation.",
      "i" = if (window) {
        "Return each occasion separately, with {.code execute(master, period =
         )}, and export it with {.code as_svrepdesign(x, type =
         \"gen_boot\")} or {.code \"fay_gen_rep\"}."
      } else {
        "Use {.code as_svrepdesign(x, type = \"gen_boot\")} or {.code
         \"fay_gen_rep\"}, which replicate the Poisson stage and the
         activation."
      },
      "i" = "Only the variance is affected, and the weights in {.field .weight}
             are unchanged."
    ),
    class = "samplyr_error_occasion_poisson",
    call = call
  )
}

#' Is the sample size of a stage random, as in Poisson sampling?
#' @noRd
is_poisson_stage <- function(design, stage) {
  identical(survey_stage_kind(design$stages[[stage]]$draw_spec), "rs_poisson")
}

#' The quota blocks of an occasion of a census master
#'
#' The sample of a one-stage census master varies only by its activation.
#' At an occasion that rotates its units, the quota of each quota block is
#' selected without replacement within the block. The block is then a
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
      below_certain = TRUE,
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
    below_certain = TRUE,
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

#' Export route of an occasion
#'
#' An activation that keeps every unit is exported with the master's design.
#' Any other occasion is exported by ultimate clusters, unless `method`
#' requests [survey::twophase()].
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

#' Are the certainty units of a stage visited in one subround only?
#'
#' Such a unit is a draw of its pool in an occasion, not a separate stratum.
#' @noRd
certainty_assigned <- function(record, stage) {
  identical(record$certainty, "assigned") &&
    as.integer(stage) %in% as.integer(record$assignment_stage %||% 1L)
}

#' An occasion's rows for export, with the zero rows its activation keeps
#'
#' A primary unit the master found empty is a zero row of every occasion that
#' activates it, once for each occasion of a window at which its panel is
#' active, as a unit with rows would be. `every_level` does the same for every
#' empty unit. A unit above the stage of the panels has no panel of its own,
#' and is in every occasion. With `notify = FALSE`, the warning is issued by
#' the call that builds the export.
#' @noRd
occasion_export_rows <- function(
  x,
  master,
  design,
  stages,
  every_level = FALSE,
  below_certain = FALSE,
  notify = TRUE,
  call = caller_env()
) {
  df <- as.data.frame(x)
  # Stops with an error for a master unit with no row in its record.
  export_rows(master, design, stages, notify = FALSE, call = call)
  rotated <- as.integer(sample_panel_record(x)$assignment_stage %||% 1L)
  found <- export_zero_records(master, design, stages, every_level = TRUE)
  records <- c(found$parents, found$drawn)
  if (length(records) == 0L) {
    return(df)
  }
  record <- prepare_panel_record(
    sample_panel_record(x),
    "A survey export",
    call = call
  )
  occasions <- sample_occasion(x)$occasion
  below_certain <- below_certain &&
    !certainty_assigned(sample_panel_record(x), stages[1])
  kept <- lapply(records, function(r) {
    zero <- empty_unit_rows(df, r, stages)
    parts <- lapply(occasions, function(w) {
      active <- record$schedule$panel[
        record$schedule$occasion == w & record$schedule$active
      ]
      on <- if (r$stage > rotated) {
        activate_panels(
          zero,
          record,
          active,
          allow_empty = TRUE,
          call = call
        )
      } else {
        always <- rep(TRUE, nrow(zero))
        list(keep = always, permanent = always)
      }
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
      if (every_level || nrow(rows) == 0L) {
        return(rows)
      }
      # A primary unit can have rows in the master and none in the occasion.
      when <- intersect(c(".period", ".subround"), names(rows))
      here <- if (length(when) == 0L) {
        df
      } else {
        vctrs::vec_slice(df, vctrs::vec_in(df[when], rows[when]))
      }
      r$rows <- rows
      cut <- cut_empty_records(
        list(r),
        here,
        design,
        stages,
        below_certain = below_certain,
        flag_only_stage = rotated
      )
      if (length(cut) > 0L) cut[[1]]$rows else rows[0, , drop = FALSE]
    })
    r$rows <- vctrs::vec_rbind(!!!parts)
    r
  })
  kept <- split(kept, rep(1:2, c(length(found$parents), length(found$drawn))))
  kept <- lapply(kept, function(part) {
    Filter(function(r) nrow(r$rows) > 0L, part)
  })
  # Execution already said which units a random-size draw emptied.
  if (notify && length(kept[["1"]]) > 0L) {
    warn_export_empty_units(kept[["1"]], design, call = call)
  }
  kept <- unlist(unname(kept), recursive = FALSE)
  zero_from <- c(
    rep(NA_integer_, nrow(df)),
    unlist(lapply(kept, function(r) rep(as.integer(r$stage), nrow(r$rows))))
  )
  df <- vctrs::vec_rbind(df, !!!lapply(kept, function(r) r$rows))
  attr(df, "zero_from") <- zero_from
  df
}
