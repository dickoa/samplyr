#' Stop with an error for an export route that would write the finalized
#' stage's correction
#'
#' A finalized reserve is exported by ultimate clusters from the single phase
#' that was finalized. The exports of two phases, an occasion, shared weights
#' and a subsample composed with its parent build the stages one by one.
#' @noRd
check_reserve_export_route <- function(x, fn_name, call = caller_env()) {
  if (holds_unfielded_units(x)) {
    check_disposition_export_route(x, fn_name, call = call)
  }
  if (!holds_settled_reserve(x)) {
    return(invisible(NULL))
  }
  reason <- if (is_null(sample_reserve_settlement(x))) {
    "Its reserve was finalized in an earlier phase."
  } else if (is_tbl_sample(sample_prev_phase(x)$sample)) {
    "It is the second phase of a two-phase sample."
  } else if (!is_null(sample_occasion(x))) {
    "It is an occasion of a master."
  } else if (identical(sample_weight_contract(x), "shared")) {
    "Its weights are shared from another sample."
  }
  if (is_null(reason)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} exports a finalized reserve by ultimate clusters only,
       from the sample in which it was finalized.",
      "x" = reason,
      "i" = "The finite population correction of the finalized stage is
             unknown, because its respondents are a random subset of a number
             of respondents that was not observed. An export of the stages one
             by one requires that correction."
    ),
    class = "samplyr_error_reserve_full_export",
    call = call
  )
}

#' Stop with an error for an export route that does not add the rows of
#' recorded units
#'
#' Units recorded as not fielded are exported from the single phase in which
#' they were recorded, once its last stage is selected. The exports of two
#' phases, an occasion and shared weights do not add their rows. Before the
#' last stage, the fielded units are weighted in units of their stage and the
#' others in final units.
#' @noRd
check_disposition_export_route <- function(x, fn_name, call = caller_env()) {
  last <- length(get_design(x)$stages)
  reason <- if (max(get_stages_executed(x)) < last) {
    "Stage {last}, the final units {.arg unit_size} counts, is not drawn
     yet."
  } else if (!is_null(sample_occasion(x))) {
    "It is an occasion of a master."
  } else if (length(sample_dispositions(x)) == 0L) {
    "Its units were recorded in an earlier phase."
  } else if (is_tbl_sample(sample_prev_phase(x)$sample)) {
    "It is the second phase of a two-phase sample."
  } else if (identical(sample_weight_contract(x), "shared")) {
    "Its weights are shared from another sample."
  }
  if (is_null(reason)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} exports units recorded as not fielded only from the
       sample in which they were recorded, once its last stage is drawn.",
      "x" = reason
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' Why a random-size Poisson stage rules out an export by ultimate clusters
#'
#' The number of primary units drawn by a Poisson stage is random, and a
#' variance with replacement omits that part. This concerns the first stage,
#' and the next one when its units are the primary units below a certainty
#' unit.
#' @return A problem, or `NULL`.
#' @noRd
ultimate_poisson_problem <- function(
  design,
  stages,
  what,
  fn_name,
  split = FALSE
) {
  first <- is_poisson_stage(design, stages[1])
  if (!first && !(split && is_poisson_stage(design, stages[2]))) {
    return(NULL)
  }
  stage <- if (first) stages[1] else stages[2]
  name <- stage_token(design, stage)
  problem(
    if (first) {
      "samplyr_error_multistage_poisson_stage1"
    } else {
      "samplyr_error_multistage_poisson_later"
    },
    c(
      "{.fn {fn_name}} exports {what} by ultimate clusters, which requires
       primary units drawn with a fixed sample size.",
      "x" = if (first) {
        "The sample size of {name}, a Poisson stage, is random."
      } else {
        "The sample size of {name}, a Poisson stage, is random, and its units
         are the primary units below a certainty unit."
      },
      "i" = "The variance would omit the variation of that sample size.",
      "i" = "Draw this stage with a method of fixed size, such as {.val
             srswor} or {.val pps_brewer}."
    ),
    paste0(
      "The export by ultimate clusters omits the variance of the random sample
       size of ",
      name
    ),
    stage = as.integer(stage)
  )
}

#' Stop with an error for a Poisson stage in the export of every stage of a
#' sample with units not fielded
#'
#' The ordinary checks stop too, but their advice names the RWYB replicates,
#' which a recorded sample does not support.
#' @noRd
check_unfielded_poisson <- function(design, stages, call = caller_env()) {
  poisson <- vapply(
    stages,
    function(stage) is_poisson_stage(design, stage),
    logical(1)
  )
  if (!any(poisson)) {
    return(invisible(NULL))
  }
  stage <- stages[which(poisson)[length(which(poisson))]]
  first <- poisson[1]
  abort_samplyr(
    c(
      "{.fn as_svydesign} cannot export every stage of a sample with units
       recorded as not fielded and a Poisson stage.",
      "x" = "{.pkg survey} has no multi-stage design with {stage_token(design,
             stage)}, whose sample size is random.",
      "i" = if (!first) {
        "Export with {.code stages = 1} to include the variance of that stage
         in the totals of the primary units."
      }
    ),
    class = if (identical(stage, stages[1])) {
      "samplyr_error_multistage_poisson_stage1"
    } else {
      "samplyr_error_multistage_poisson_later"
    },
    call = call
  )
}

#' Stop with an error for a `pps` object on a sample with units not fielded
#'
#' Such an object describes stage 1 alone.
#' @noRd
check_unfielded_pps <- function(pps, call = caller_env()) {
  if (is_null(pps) || identical(pps, "brewer") || isFALSE(pps)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg pps} must be {.code \"brewer\"} or {.code FALSE} for a sample with
       units recorded as not fielded.",
      "i" = "The other values describe the first stage alone, and the export of
             units not fielded requires every stage.",
      "i" = "Omit {.arg pps} for the default treatment of each stage."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}

#' Description of an ultimate-cluster export of a sample, for messages
#' @noRd
ultimate_route_label <- function(x) {
  if (holds_settled_reserve(x)) {
    "a finalized reserve"
  } else {
    "a sample with units recorded as not fielded"
  }
}

#' Labels for the pools of a settlement, as cli-safe text
#' @noRd
reserve_pool_labels <- function(keys, which) {
  labels <- if (ncol(keys) > 0L) {
    do.call(
      paste,
      c(
        lapply(names(keys), function(v) paste0(v, " = ", keys[[v]][which])),
        sep = ", "
      )
    )
  } else {
    rep("the whole frame", sum(which))
  }
  escape <- function(x) {
    gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  }
  shown <- escape(utils::head(labels, 5L))
  more <- length(labels) - length(shown)
  c(
    stats::setNames(shown, rep(" ", length(shown))),
    if (more > 0L) {
      c(" " = paste0("and ", more, " more pool", if (more > 1L) "s"))
    }
  )
}

#' Warn or stop with an error for pools with eligible units and no respondent
#'
#' Their weight goes to rows for their eligible nonrespondents, from which a
#' nonresponse adjustment can move it to respondents. Below the reserve stage
#' those rows would require the weights of units never contacted in the
#' field, so a sample with a stage selected after finalization stops with an
#' error instead.
#' @noRd
check_reserve_respondents <- function(
  pools,
  record,
  stages,
  fn_name,
  call = caller_env()
) {
  empty <- pools$no_respondent
  if (!any(empty)) {
    return(invisible(NULL))
  }
  shown <- reserve_pool_labels(record$keys, empty)
  n <- sum(empty)
  if (!identical(as.integer(record$stage), as.integer(max(stages)))) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} cannot export a pool without a respondent after a
         stage below its reserve is drawn.",
        "x" = "{cli::qty(n)}{?This pool has/These pools have} eligible units or
               units of unknown eligibility, and no interview.",
        shown,
        "i" = "The rows of the nonrespondents would count stage {record$stage}
               units in a design weighted in units of stage {max(stages)}, and
               no stage {max(stages)} unit was reached in such a pool.",
        "i" = "Export the finalized sample before drawing the next stage, or
               merge that stratum with an adjacent stratum in the design."
      ),
      class = "samplyr_error_reserve_no_respondent",
      call = call
    )
  }
  warn_samplyr(
    c(
      "{n} pool{?s} ha{?s/ve} eligible units and no respondent.",
      shown,
      "i" = "In each such pool, every eligible unit that did not respond is
             exported as one row, coded as an eligible noninterview, and these
             rows sum to the estimated eligible weight of the pool. Their
             analysis variables are {.code NA}, so estimates require {.code
             na.rm = TRUE}.",
      "i" = "That weight is excluded from estimates until a nonresponse
             adjustment or a calibration transfers it to respondents, for
             example with {.fn svrep::redistribute_weights} on a replicate
             design or {.fn survey::calibrate}."
    ),
    class = "samplyr_warning_reserve_no_respondent",
    call = call
  )
  invisible(NULL)
}

#' Rows that represent the attempted units dropped at finalization
#'
#' For each pool, one row is added per dropped unit counted in its estimate,
#' from the units recorded in the settlement, at the weight of the stages above
#' times `N / (k - s - u)`, so the weights of the pool sum to `N` at every
#' stage. For a pool with respondents, its ineligible units are added, because
#' the weights of its respondents account for its eligible nonrespondents. For a
#' pool with no respondent, its ineligible units and its eligible nonrespondents
#' are added, and the eligible nonrespondents account for the estimated eligible
#' count, coded as non-interviews. When all attempted units of a pool are of
#' unknown eligibility, the estimate is divided among them: as eligible
#' nonrespondents when the estimate is positive, as ineligible units when it is
#' zero. When the estimate is positive and below `N`, one more row with no
#' recorded unit (0 in `unit_col`) accounts for the estimated ineligible units,
#' so the weights sum to `N` too. `unit_col` is the column that identifies the
#' recorded unit of each row, a name free in `df`. `unit_vars` are columns
#' constant within a unit, such as the first stage's zone, whose values each row
#' copies from its recorded unit.
#' @noRd
reserve_unit_rows <- function(df, record, unit_col, unit_vars = character(0)) {
  pools <- record$pools
  units <- record$units
  # One row per unit, the first of a unit drawn as a cluster.
  first <- !duplicated(units$unit)
  pool <- units$pool[first]
  code <- units$code[first]
  resolved <- (pools$n_attempted - pools$stopped - pools$n_unknown)[pool]
  none <- pools$n_respondents[pool] == 0L
  unknown_only <- resolved == 0L
  positive <- pools$eligible[pool] > 0
  eligible <- none & ifelse(unknown_only, code == 3L & positive, code == 2L)
  ineligible <- ifelse(unknown_only, none & code == 3L & !positive, code == 4L)
  upper <- pools$upper_weight[pool]
  weight <- ifelse(
    unknown_only,
    upper *
      ifelse(positive, pools$eligible[pool], pools$N[pool]) /
      pools$n_attempted[pool],
    upper * pools$N[pool] / resolved
  )
  column <- record$column
  unit_row <- which(first)
  block <- function(keep, code_value, word) {
    out <- reserve_key_rows(df, record, pool[keep])
    for (v in intersect(unit_vars, names(units$rows))) {
      out[[v]] <- vctrs::vec_cast(units$rows[[v]][unit_row[keep]], df[[v]])
    }
    out$.weight <- weight[keep]
    # The recorded unit, read by a frame stack and dropped from the design.
    out[[unit_col]] <- unit_row[keep]
    if (!is_null(column) && column %in% names(df)) {
      out[[column]] <- reserve_category_value(
        df[[column]],
        sum(keep),
        code_value,
        word
      )
    }
    out
  }
  # The ineligible share of a pool whose units are all unknown has no
  # separate unit, so its row identifies the pool and one unit's zone.
  shared <- unknown_only & positive
  shared[shared] <- !duplicated(pool[shared])
  rest <- (pools$N - pools$eligible)[pool]
  shared <- shared & rest > 0
  extra <- block(shared, 4, "ineligible")
  if (nrow(extra) > 0L) {
    extra$.weight <- upper[shared] * rest[shared]
    # 0 marks a row of no recorded unit, NA a row of the sample.
    extra[[unit_col]] <- 0L
  }
  vctrs::vec_rbind(
    block(ineligible, 4, "ineligible"),
    block(eligible, 2, "noninterview"),
    extra
  )
}

#' Rows that have the keys of the given pools, with their certainty
#' @noRd
reserve_key_rows <- function(df, record, rows) {
  out <- vctrs::vec_init(df, length(rows))
  keys <- record$keys
  for (v in intersect(names(keys), names(df))) {
    out[[v]] <- vctrs::vec_cast(keys[[v]][rows], df[[v]])
  }
  certain <- record$pools$certainty
  if (!is_null(certain)) {
    if (".certainty_1" %in% names(df)) {
      out$.certainty_1 <- certain[rows]
    }
    # A census parent records its certainty as a probability of 1.
    if (".weight_1" %in% names(df)) {
      out$.weight_1[certain[rows]] <- 1
    }
  }
  out
}

#' A category in the type of the user's response status column
#' @noRd
reserve_category_value <- function(x, n, code, word) {
  if (is.factor(x)) {
    levels <- union(levels(x), word)
    return(factor(rep(word, n), levels = levels))
  }
  if (is.numeric(x)) {
    return(vctrs::vec_cast(rep(code, n), x))
  }
  rep(word, n)
}

#' Export a finalized reserve, or units not fielded, by ultimate clusters
#'
#' The first stage's units are the clusters, its variance strata the strata
#' (its stratification, crossed with the zones of a zoned plan or replaced by
#' the variance strata of a plan with one unit per zone), with no finite
#' population correction. The unit totals include every later stage, the
#' finalized one included. For a first-stage reserve, its ineligible units
#' are added as rows, so the estimated eligible count enters the variance. A
#' unit selected with certainty is a separate stratum, as in an occasion, and
#' a reserve at the stage below it is exported as a first-stage reserve of
#' that stratum. A certainty unit not fielded is a census stratum, which
#' `census_fpc = TRUE` gives a correction of one unit out of one so that
#' survey computes no variance there.
#' @noRd
build_reserve_svydesign <- function(
  x,
  nest,
  dots,
  fn_name,
  check_lonely = TRUE,
  census_fpc = FALSE,
  every_level = FALSE,
  below_certain = FALSE,
  relax_unsupported = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  design <- get_design(x)
  stages <- get_stages_executed(x)
  record <- sample_reserve_settlement(x)
  if (every_level) {
    later <- vapply(stages[-1L], is_poisson_stage, logical(1), design = design)
    check_empty_pools_recorded(x, any(later), call = call)
  }
  df <- export_rows(
    x,
    design,
    stages,
    every_level = every_level,
    below_certain = below_certain,
    call = call
  )
  spec <- export_stage_spec(df, design, stages[1])
  entry <- spec$stage[[1]]
  if (length(stages) > 1L && identical(entry$unit$kind, "element")) {
    abort_survey_midstage_element(stages[1], call = call)
  }
  check_poisson <- function(split) {
    found <- ultimate_poisson_problem(
      design,
      stages,
      what = ultimate_route_label(x),
      fn_name = fn_name,
      split = split
    )
    if (!is_null(found)) {
      abort_problem(found, call = call)
    }
  }
  unsupported <- function(stage) {
    identical(
      survey_stage_kind(design$stages[[stage]]$draw_spec),
      "unsupported"
    )
  }
  # A finalized reserve has no better export, so it has a warning instead.
  check_unsupported <- function(stage) {
    if (unsupported(stage) && is_null(record) && !relax_unsupported) {
      abort_variance_method_unsupported(design, stage, call = call)
    }
  }
  check_poisson(split = FALSE)
  check_unsupported(stages[1])
  if (!is_null(record)) {
    check_reserve_respondents(
      record$pools,
      record,
      stages,
      fn_name,
      call = call
    )
  }
  # A free name, since a user column may be called `.reserve_unit`.
  unit_col <- free_column_name(df, ".reserve_unit")
  # An added row keeps its primary unit's zone, read from the unit itself
  # since the unit may have no row left in the export.
  zone_vars <- intersect(
    paste0(c(".zone_", ".variance_stratum_"), stages[1]),
    names(df)
  )
  blocks <- list()
  if (!is_null(record)) {
    blocks <- list(list(
      stage = record$stage,
      rows = reserve_unit_rows(df, record, unit_col, zone_vars)
    ))
  }
  for (held in sample_dispositions(x)) {
    warn_disposition_no_fielded(held, call = call)
    blocks <- c(
      blocks,
      list(list(
        stage = held$stage,
        rows = disposition_unit_rows(df, held, design)
      ))
    )
  }
  # Each hit of a primary unit selected with replacement is a separate unit.
  unit_vars <- reserve_primary_vars(design, stages[1], df)
  first_added <- rep(FALSE, nrow(df))
  placeholder_from <- attr(df, "zero_from")
  for (block in blocks) {
    added <- block$rows
    if (nrow(added) == 0L) {
      next
    }
    first_added <- c(first_added, rep(block$stage == stages[1], nrow(added)))
    placeholder_from <- c(
      placeholder_from,
      rep(as.integer(block$stage) + 1L, nrow(added))
    )
    # At the first stage each added row is a separate unit.
    fresh <- max(c(entry$unit$id, 0L)) + seq_len(nrow(added))
    # Below the first stage an added row joins its primary unit, if exported.
    if (block$stage > stages[1] && length(unit_vars) > 0L) {
      at <- vctrs::vec_match(added[unit_vars], df[unit_vars])
      fresh[!is.na(at)] <- entry$unit$id[at[!is.na(at)]]
      absent <- is.na(at)
      fresh[absent] <- max(c(entry$unit$id, 0L)) +
        vctrs::vec_group_id(added[absent, unit_vars, drop = FALSE])
    }
    entry$unit$id <- c(entry$unit$id, fresh)
    df <- vctrs::vec_rbind(df, added)
  }
  spec$n_rows <- nrow(df)
  # The added rows have their unit's certainty and population count. The
  # units of a census stratum are certain too, as in the ordinary export.
  entry$certainty <- stage1_sure_rows(
    df,
    design,
    stages,
    flag_only_stage = record$stage
  )
  entry$pop_count <- df[[stage_column("fpc", stages[1])]]
  vars <- entry$strata$user %||% character(0)
  sure <- self_represent(
    df,
    entry,
    vars,
    design,
    stages,
    flag_only_stage = record$stage,
    placeholder_from = placeholder_from,
    whole = if (length(stages) == 2L && isTRUE(record$stage == stages[2])) {
      worked_whole_rows(df, record)
    } else {
      rep(FALSE, nrow(df))
    }
  )
  df <- sure$df
  entry <- sure$entry
  vars <- sure$vars
  if (any(sure$split)) {
    check_poisson(split = TRUE)
    check_unsupported(stages[2])
  }
  if (!is_null(record)) {
    resampled <- c(
      if (!all(sure$sure)) stages[1],
      if (any(sure$split)) stages[2]
    )
    warn_reserve_approximation(
      design,
      Filter(unsupported, resampled),
      call = call
    )
  }
  # A certainty unit not fielded, and a fully worked one-stage pool, are the
  # same in every sample and form separate census strata.
  census <- (entry$certainty & first_added) | sure$census
  if (length(stages) == 1L && !is_null(record)) {
    census <- census | worked_whole_rows(df, record)
  }
  if (any(census)) {
    census_col <- free_name(names(df), ".census")
    df[[census_col]] <- ifelse(census, entry$unit$id, 0L)
    vars <- c(vars, census_col)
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
  strata <- spec_survey_strata(
    spec,
    df,
    id_stage_indices = id_info$stage_indices
  )
  df <- strata$df
  if (check_lonely) {
    # A census stratum of one unit is no lonely stratum.
    checked <- spec
    checked$stage[[1]]$census_rows <- census |
      census_rows(df, design, stages, entry, record$stage)
    warn_lonely_strata(
      checked,
      design,
      id_info$stage_indices,
      declare_hint = FALSE,
      call = call
    )
    if (!every_level && !below_certain) {
      warn_certain_empty_units(x, design, stages, call = call)
    }
  }
  reserve_units <- df[[unit_col]]
  df[[unit_col]] <- NULL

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
  # The other strata take no correction. Replicates keep a census stratum's
  # weight through `survey.lonely.psu` instead.
  if (census_fpc && any(census)) {
    fpc_col <- free_name(names(df), ".fpc_census")
    args$data[[fpc_col]] <- ifelse(census, 1, Inf)
    args$fpc <- stats::as.formula(paste0("~", fpc_col))
  }
  result <- survey_svydesign(args)
  # Which recorded unit each added row represents, `NA` on the sample's.
  attr(result, "samplyr_reserve_units") <- reserve_units
  attr(result, "samplyr_census_rows") <- census
  result
}

#' Stop with an error for survey's bootstrap on a sampled stratum of one
#' ultimate cluster
#'
#' Census strata are excluded from the resampling, so only the sampled strata
#' are counted, as for the first-stage strata of the ordinary export.
#' @noRd
check_bootstrap_ultimate_singletons <- function(
  svy,
  type,
  call = caller_env()
) {
  drawn <- !attr(svy, "samplyr_census_rows")
  if (!any(drawn)) {
    return(invisible(NULL))
  }
  n_psu <- tapply(svy$cluster[[1]][drawn], svy$strata[[1]][drawn], function(p) {
    length(unique(p))
  })
  n_lonely <- sum(n_psu == 1L)
  if (n_lonely > 0L) {
    abort_bootstrap_singletons(
      type,
      "{.code type = \"bootstrap\"} cannot replicate {n_lonely} strat{?um/a}
       of the ultimate clusters with a single primary unit.",
      call = call
    )
  }
  invisible(NULL)
}

#' Replicate the ultimate clusters of a recorded sample, census strata kept
#'
#' A census stratum is excluded from the resampling and keeps its full weight
#' in every replicate, as a census unit of the ordinary export does. If it
#' were resampled with the others, a stratum of one unit would stop JKn and
#' the subbootstrap with an error, and would lower the scale that survey's
#' bootstrap applies to every stratum.
#' @noRd
svrep_census_kept <- function(svy, type, ...) {
  df <- svy$variables
  weight <- 1 / svy$prob
  drawn <- !attr(svy, "samplyr_census_rows")
  if (!any(drawn)) {
    return(zero_variance_svrep(
      df,
      weight,
      switch(type, auto = "JKn", type),
      replicate_mse(list(...)),
      replicates = list(...)$replicates
    ))
  }
  taken <- names(df)
  psu_col <- free_name(taken, ".rep_psu")
  stratum_col <- free_name(c(taken, psu_col), ".rep_stratum")
  weight_col <- free_name(c(taken, psu_col, stratum_col), ".rep_weight")
  conv <- df[drawn, , drop = FALSE]
  conv[[psu_col]] <- svy$cluster[[1]][drawn]
  conv[[stratum_col]] <- svy$strata[[1]][drawn]
  conv[[weight_col]] <- weight[drawn]
  drawn_design <- survey::svydesign(
    ids = stats::as.formula(paste0("~", psu_col)),
    strata = stats::as.formula(paste0("~", stratum_col)),
    weights = stats::as.formula(paste0("~", weight_col)),
    data = conv,
    nest = TRUE
  )
  replicated <- survey::as.svrepdesign(drawn_design, type = type, ...)
  analysis <- stats::weights(replicated, type = "analysis")
  full <- matrix(weight, nrow(df), ncol(analysis))
  full[drawn, ] <- analysis
  spliced <- survey::svrepdesign(
    variables = df,
    repweights = full,
    weights = weight,
    type = switch(replicated$type, subbootstrap = "bootstrap", replicated$type),
    rho = if (identical(replicated$type, "Fay")) replicated$rho,
    scale = if (!replicated$type %in% c("BRR", "Fay")) replicated$scale,
    rscales = replicated$rscales,
    combined.weights = TRUE,
    mse = replicated$mse
  )
  spliced$type <- replicated$type
  compress_replicate_weights(spliced, list(...)[["compress"]])
}

#' Rows of the fully worked pools of a finalized reserve
#'
#' A pool in which every unit was attempted, with each eligible unit a
#' respondent and none of unknown eligibility, has the same units and
#' weights in every sample.
#' @noRd
worked_whole_rows <- function(df, record) {
  pools <- record$pools
  whole <- pools$n_attempted == pools$N &
    pools$n_unknown == 0L &
    pools$n_respondents == pools$n_eligible &
    pools$dropped == 0L
  keys <- record$keys
  if (!any(whole)) {
    return(logical(nrow(df)))
  }
  if (is_null(keys) || ncol(keys) == 0L) {
    return(rep(TRUE, nrow(df)))
  }
  vctrs::vec_in(df[names(keys)], keys[whole, , drop = FALSE])
}

#' Warn that a finalized reserve's variance leaves out the constraints of the
#' primary units' selection
#'
#' A spatial or bounded draw has no linearization, and the replicate types with
#' a form for it require every stage, which a finalized reserve does not give.
#' Its units are read as drawn with replacement in every export.
#' @param stages The stages whose units are the ultimate clusters, cut to those
#'   without a variance estimator.
#' @noRd
warn_reserve_approximation <- function(design, stages, call = caller_env()) {
  for (stage in stages) {
    method <- design$stages[[stage]]$draw_spec$method
    warn_samplyr(
      c(
        "The variance of this finalized reserve does not include the effect of
         the method {.val {method}} at {stage_token(design, stage)}.",
        "x" = "The units of that stage are treated as drawn with replacement.
               The standard error can be much too large for an outcome related
               to the variables that the method spreads or balances.",
        "i" = "No export of a finalized reserve estimates that effect. Estimates
               are unchanged."
      ),
      class = "samplyr_warning_reserve_approximation",
      stage = as.integer(stage),
      method = method,
      call = call
    )
  }
  invisible(NULL)
}

#' Warn of the pools of a record where no unit was fielded
#'
#' The weight of such a pool is on the rows of its units not fielded, whose
#' analysis variables are `NA`, and an adjustment inside the pool has no
#' fielded unit to move it to. Ineligible units have no eligible weight.
#' @noRd
warn_disposition_no_fielded <- function(record, call = caller_env()) {
  counts <- record$pools$counts
  empty <- counts$n_worked == 0L & (counts$n_nonworked + counts$n_unknown) > 0L
  if (!any(empty)) {
    return(invisible(NULL))
  }
  n <- sum(empty)
  stage <- record$stage
  warn_samplyr(
    c(
      "{n} pool{?s} of stage {stage} ha{?s/ve} units not fielded and no
       fielded unit.",
      reserve_pool_labels(record$pools$keys, empty),
      "i" = "Each unit not fielded is exported as a row with its weight and
             {.code NA} in the analysis variables, so that weight is excluded
             from estimates until an adjustment transfers it.",
      "i" = "Within such a pool, no fielded unit can receive that weight. Use a
             weighting class that includes pools with fielded units."
    ),
    class = "samplyr_warning_disposition_no_fielded",
    call = call
  )
}

#' The rows of the units not fielded at a stage, for an export of every stage
#'
#' The row has the unit's values through its stage, and below it a single
#' take-all unit, as for an empty unit, so it contributes to the variance of
#' its stage and of the stages above, and adds none below.
#' @noRd
unfielded_stage_rows <- function(df, record, design, stages) {
  rows <- disposition_unit_rows(df, record, design)
  placeholder <- empty_unit_rows(
    df,
    list(stage = record$stage + 1L, replicate = NA, rows = rows),
    stages
  )
  placeholder$.weight <- rows$.weight
  placeholder
}

#' Rows that represent the units not fielded at a stage
#'
#' One row per unit coded 2, 3 or 4, with the values the unit had when it
#' was recorded, its code in the user's column, and a weight equal to its
#' weight through its stage times its count of final units. The columns of
#' later stages and of joined outcomes are `NA`, and so is a column that
#' varies within the units of the stage in the exported rows.
#' @noRd
disposition_unit_rows <- function(df, record, design) {
  rows <- record$units$rows
  out <- vctrs::vec_init(df, nrow(rows))
  path <- unit_path_vars(design, record$stage, df)
  own <- names(df)
  if (length(path) > 0L) {
    unit <- as.integer(vctrs::vec_group_id(df[path]))
    own <- unit_level_columns(df, unit, c(path, record$column))
  }
  for (v in intersect(names(rows), own)) {
    out[[v]] <- vctrs::vec_cast(rows[[v]], df[[v]])
  }
  out$.weight <- rows$.weight * rows[[record$unit_size]]
  out$.sample_id <- rep(NA_integer_, nrow(out))
  out
}
