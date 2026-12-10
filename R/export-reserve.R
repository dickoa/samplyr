#' Refuse an export route that would write the settled stage's correction
#'
#' A settled reserve exports by ultimate clusters from the single phase
#' that settled it. Two phases, an occasion, shared weights and a subsample
#' composed with its parent each build the stages one by one.
#' @noRd
check_reserve_export_route <- function(x, fn_name, call = caller_env()) {
  if (holds_unfielded_units(x)) {
    check_disposition_export_route(x, fn_name, call = call)
  }
  if (!holds_settled_reserve(x)) {
    return(invisible(NULL))
  }
  reason <- if (is_null(sample_reserve_settlement(x))) {
    "Its reserve was settled in an earlier phase."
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
      "{.fn {fn_name}} exports a settled reserve by ultimate clusters, from
       the sample that settled it.",
      "x" = reason,
      "i" = "The settled stage's finite population correction is unknown,
             since its respondents are a random subset of a respondent count
             the field never observed. An export that builds the stages one
             by one would need it."
    ),
    class = "samplyr_error_reserve_full_export",
    call = call
  )
}

#' Refuse an export route that would build the stages of recorded units
#'
#' Units recorded as not fielded are exported by ultimate clusters, from the
#' single phase that recorded them, once its last stage is drawn. Two
#' phases, an occasion and shared weights each build the stages one by one,
#' and those units have no rows below their stage. Before the last stage,
#' the fielded units weigh in their own units and the others in final units.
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
      "{.fn {fn_name}} exports units recorded as not fielded by ultimate
       clusters, from the sample that recorded them.",
      "x" = reason,
      "i" = "Such a unit has no rows at the stages below it, which an export
             that builds the stages one by one would need."
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' What an ultimate-cluster export of a sample holds, for messages
#' @noRd
ultimate_route_label <- function(x) {
  if (holds_settled_reserve(x)) {
    "a settled reserve"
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

#' Pools with eligible units and no respondent, warned or refused
#'
#' Their weight goes to rows for their eligible nonrespondents, which a
#' nonresponse adjustment can move to respondents. Below the reserve stage those
#' rows would need the weights of units the field never reached, so a sample
#' that drew a stage after settling is refused instead.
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
        "{.fn {fn_name}} cannot export a pool with no respondent once a
         stage below its reserve is drawn.",
        "x" = "{cli::qty(n)}{?This pool holds/These pools hold} eligible
               units or units of unknown eligibility, and no interview.",
        shown,
        "i" = "Its nonrespondents' rows would carry a count of stage
               {record$stage} units into a design weighted in units of
               stage {max(stages)}, which the field never reached there.",
        "i" = "Export the settled sample before drawing the next stage, or
               combine that stratum with a neighbor in the design."
      ),
      class = "samplyr_error_reserve_no_respondent",
      call = call
    )
  }
  warn_samplyr(
    c(
      "{n} pool{?s} ha{?s/ve} eligible units and no respondent.",
      shown,
      "i" = "Each is exported as one row per eligible unit that did not
             respond, coded as an eligible non-interview, which together
             carry the pool's estimated eligible weight. Their analysis
             variables hold {.code NA}, so estimates need
             {.code na.rm = TRUE}.",
      "i" = "Estimates leave that weight out until a nonresponse adjustment
             or a calibration moves it to respondents, such as
             {.fn svrep::redistribute_weights} on a replicate design or
             {.fn survey::calibrate}."
    ),
    class = "samplyr_warning_reserve_no_respondent",
    call = call
  )
  invisible(NULL)
}

#' Rows that stand for the attempted units a settlement drops
#'
#' Each pool adds one row per dropped unit its estimate counts, from the
#' units the settlement records, at the weight of the stages above times
#' `N / (k - s - u)`, so its weights sum to `N` at every stage. A pool with
#' respondents adds its ineligible units, since its respondents carry its
#' eligible nonrespondents. A pool with no respondent adds its ineligible
#' units and its eligible nonrespondents, which then carry its estimated
#' eligible count, coded as non-interviews. A pool whose attempted units are
#' all of unknown eligibility shares its estimate among them: as eligible
#' nonrespondents when the estimate is positive, as ineligible units when it
#' is zero. When the estimate is positive and below `N`, one more row with no
#' recorded unit (0 in `unit_col`) carries its estimated ineligible units, so
#' its weights sum to `N` too. `unit_col` names the column that gives each
#' row's recorded unit,
#' a name free in `df`. `unit_vars` are columns constant within a unit, such
#' as the first stage's zone, which each row takes from its recorded unit.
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
  # The ineligible share of a pool whose units are all unknown has no unit
  # of its own, so its row names the pool, with the zone of a unit of it.
  shared <- unknown_only & positive & first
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

#' Rows that carry the keys of the given pools, with their certainty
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

#' Export a settled reserve by ultimate clusters
#'
#' The first stage's units are the clusters, its variance strata the strata
#' (its stratification, crossed with the zones of a zoned plan or replaced by
#' the variance groups of a plan drawing one unit per zone), with no finite
#' population correction. Every later stage,
#' the settled one included, is carried in the unit totals. A first-stage
#' reserve adds its ineligible units as rows, so the eligible count it
#' estimates enters the variance. A unit taken with certainty is a stratum
#' of its own, as in an occasion, and a reserve at the stage below it is
#' exported as a first-stage reserve of that stratum. A certainty unit not
#' fielded is a census stratum, which `census_fpc = TRUE` gives a correction
#' of one unit out of one so that survey reads no variance there.
#' @noRd
build_reserve_svydesign <- function(
  x,
  nest,
  dots,
  fn_name,
  check_lonely = TRUE,
  census_fpc = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  design <- get_design(x)
  stages <- get_stages_executed(x)
  record <- sample_reserve_settlement(x)
  df <- export_rows(x, design, stages, call = call)
  spec <- export_stage_spec(df, design, stages[1])
  entry <- spec$stage[[1]]
  if (length(stages) > 1L && identical(entry$unit$kind, "element")) {
    abort_survey_midstage_element(stages[1], call = call)
  }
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
    paste0(c(".zone_", ".variance_group_"), stages[1]),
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
      list(list(stage = held$stage, rows = disposition_unit_rows(df, held)))
    )
  }
  # Each draw of a primary unit drawn with replacement is a unit apart.
  unit_vars <- reserve_primary_vars(design, stages[1], df)
  first_added <- rep(FALSE, nrow(df))
  for (block in blocks) {
    added <- block$rows
    if (nrow(added) == 0L) {
      next
    }
    first_added <- c(first_added, rep(block$stage == stages[1], nrow(added)))
    # At the first stage each added row is a unit of its own.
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
  # The added rows carry their unit's certainty and population count. A
  # census stratum's units are certain too, as in the ordinary export.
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
    flag_only_stage = record$stage
  )
  df <- sure$df
  entry <- sure$entry
  vars <- sure$vars
  # A certainty unit not fielded, and a one-stage pool worked whole, are the
  # same in every sample: census strata of their own.
  census <- entry$certainty & first_added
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
  # Which recorded unit each added row stands for, `NA` on the sample's.
  attr(result, "samplyr_reserve_units") <- reserve_units
  attr(result, "samplyr_census_rows") <- census
  result
}

#' Refuse survey's bootstrap on a drawn stratum of one ultimate cluster
#'
#' Census strata are left out of the resampling, so only the drawn strata
#' are counted, as the ordinary export counts its first-stage strata.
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

#' Replicate the ultimate clusters of a recorded sample, census strata whole
#'
#' A census stratum is left out of the resampling and keeps its full weight
#' in every replicate, as a census unit of the ordinary export does.
#' Resampled with the others, a stratum of one unit stops JKn and the
#' subbootstrap, and lowers the scale survey's bootstrap gives every
#' stratum.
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

#' Rows of the pools a settled reserve worked whole
#'
#' A pool whose every unit was attempted, with each eligible unit a
#' respondent and none of unknown eligibility, holds the same units and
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

#' Warn of the pools of a record where no unit was fielded
#'
#' Such a pool's weight sits on the rows of its units not fielded, whose
#' analysis variables hold `NA`, and an adjustment inside the pool has no
#' fielded unit to move it to. Ineligible units carry no eligible weight.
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
      "i" = "Each unit not fielded is exported as a row at its weight, with
             {.code NA} in the analysis variables, so estimates leave that
             weight out until an adjustment moves it.",
      "i" = "An adjustment inside such a pool has no fielded unit to move
             it to. Widen the weighting class to include pools with fielded
             units."
    ),
    class = "samplyr_warning_disposition_no_fielded",
    call = call
  )
}

#' Rows that stand for the units a stage did not field
#'
#' One row per unit coded 2, 3 or 4, with the columns the unit held when it
#' was recorded, its code in the user's column, and a weight equal to its
#' weight through its stage times its count of final units. The columns of
#' later stages and of joined outcomes hold `NA`.
#' @noRd
disposition_unit_rows <- function(df, record) {
  rows <- record$units$rows
  out <- vctrs::vec_init(df, nrow(rows))
  for (v in intersect(names(rows), names(df))) {
    out[[v]] <- vctrs::vec_cast(rows[[v]], df[[v]])
  }
  out$.weight <- rows$.weight * rows[[record$unit_size]]
  out$.sample_id <- NA_integer_
  out
}
