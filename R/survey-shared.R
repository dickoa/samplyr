#' Replicate weights for a sample whose weights were shared
#'
#' The function fixes the order of two operations. Weight sharing is linear
#' in the source weights, so the recorded operator is applied to each
#' replicate weight as it is applied to the base weights. Replicate weights
#' built from the target rows would be wrong, because those rows were not
#' sampled and resampling them describes a selection that did not happen.
#'
#' The source sample is therefore replicated first, by its design and
#' through the usual export, and the operator is applied in each replicate.
#' Every restriction of the source export (unequal probability, Poisson,
#' systematic, balanced, spatial) is raised by that call, and sharing
#' weights makes no replicate method more exact.
#'
#' @return A `svyrep.design` over the target rows.
#' @noRd
svrep_from_shared_weights <- function(
  x,
  type,
  systematic_variance,
  dots,
  call = caller_env()
) {
  record <- prepare_weight_share_record(
    attr(x, "metadata")$weight_share,
    "A replicate export",
    call = call
  )
  check_weight_share_alignment(x, "as_svrepdesign", call = call)
  if (nrow(x) == 0L) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} requires at least one row in the result of
         {.fn share_weights}.",
        "x" = "No selected source unit is linked to a target unit, so the
               result has no row for the replicate weights.",
        "i" = "Check that {.arg by} matches the source sample to the columns
               of {.arg links} that contain the same identifiers."
      ),
      class = "samplyr_error_svrep_conversion_failed",
      call = call
    )
  }
  # Restore target rows to the operator's recorded order.
  pos <- align_share_rows(x, record, "as_svrepdesign", call = call)

  # Stop here on a source that the replicate type does not support.
  # The generalized replicate types accept a two-phase source.
  survey_validate_phase_support(
    record$source_sample,
    allow_twophase = type %in% genrep_types,
    fn_name = "as_svrepdesign",
    message = shared_twophase_source_message(type),
    class = "samplyr_error_share_weights_twophase_source",
    call = call
  )

  # The export of the shared weights has already warned about its arguments.
  source_rep <- withCallingHandlers(
    rlang::exec(
      as_svrepdesign,
      record$source_sample,
      type = type,
      systematic_variance = systematic_variance,
      !!!dots
    ),
    samplyr_warning_replicate_argument_ignored = function(w) {
      rlang::cnd_muffle(w)
    }
  )

  # The zero rows of empty units follow the source rows and have no target.
  source_rows <- share_source_rows(
    record$source_sample,
    source_rep,
    record$operator$n_source,
    type,
    call = call
  )
  analysis <- as.matrix(
    stats::weights(source_rep, type = "analysis")
  )[source_rows, , drop = FALSE]
  sampling <- stats::weights(source_rep, type = "sampling")[source_rows]

  # The operator gives rows in recorded order. They are returned in the
  # sample's own, which a frame stack pairs with its rows.
  current <- order(pos)
  shared_analysis <- apply_share_operator(record$operator, analysis)[
    current,
    ,
    drop = FALSE
  ]
  shared_base <- apply_share_operator(record$operator, sampling)[current]

  variables <- as.data.frame(x)
  rownames(variables) <- NULL
  variables[[".weight"]] <- shared_base

  result <- survey::svrepdesign(
    data = variables,
    repweights = shared_analysis,
    weights = shared_base,
    # Replicate columns already contain full analysis weights.
    combined.weights = TRUE,
    type = "other",
    scale = source_rep$scale,
    rscales = source_rep$rscales,
    mse = source_rep$mse
  )
  result <- compress_replicate_weights(result, dots[["compress"]])

  # Copy the approximation flag of the source to the target rows.
  attr(result, "samplyr_systematic_variance") <-
    attr(source_rep, "samplyr_systematic_variance")
  attr(result, "samplyr_weight_share") <- list(
    algorithm = record$algorithm,
    version = record$version,
    within_mode = record$within_mode,
    n_source_rows = nrow(record$source_sample)
  )
  report_share_coverage(
    result,
    union_share_coverage(list(record)),
    where = " from this frame",
    call = call
  )
}

#' The rows of a source's replicate export, in the source's own order
#'
#' The share operator reads the source rows in the order they were
#' recorded. The generalized types return the rows of a sample in draw
#' order, by `.sample_id`, so each source row is found by its id there, and
#' a row that is not found stops with an error rather than being read by
#' position. The other types, and a source whose ids do not identify its
#' rows, keep the order of the source.
#' @noRd
share_source_rows <- function(
  source,
  source_rep,
  n_source,
  type,
  call = caller_env()
) {
  rows <- seq_len(n_source)
  id <- source[[".sample_id"]]
  if (
    !type %in% genrep_types ||
      is_null(id) ||
      anyNA(id) ||
      anyDuplicated(id) > 0L
  ) {
    return(rows)
  }
  exported <- source_rep$variables[[".sample_id"]]
  at <- if (!is_null(exported)) match(id, exported)
  if (
    is_null(at) ||
      anyNA(at) ||
      length(at) != n_source ||
      anyDuplicated(exported[exported %in% id]) > 0L
  ) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} requires each row of the source sample to
         appear exactly once in the replicate design.",
        "x" = "The {.val {type}} replicate design identifies the source rows
               by {.field .sample_id}, and some source rows are absent from it
               or appear more than once."
      ),
      class = "samplyr_error_weight_share_misaligned",
      call = call
    )
  }
  at
}

#' Warn that source units linked to no target are exported as zero rows
#'
#' A zero row includes an unlinked source unit in the variance with a total
#' of 0, and estimates then require `na.rm = TRUE`.
#' @noRd
warn_share_unlinked <- function(n_zero, call = caller_env()) {
  if (n_zero > 0L) {
    warn_samplyr(
      c(
        "{n_zero} selected source unit{?s} {?is/are} linked to no target
         unit, and {.fn as_svydesign} exports {?it/each} as a row with
         weight 0.",
        "i" = "Totals and counts are unchanged, and the variance includes
               {cli::qty(n_zero)}{?this unit/these units} with a total of 0.",
        "i" = "The target variables of {cli::qty(n_zero)}{?this row/these
               rows} are
               {.code NA}, so estimates require {.code na.rm = TRUE}."
      ),
      class = "samplyr_warning_export_empty_parent",
      n_empty = n_zero,
      call = call
    )
  }
  invisible(NULL)
}

#' Export a weight-share transformation as its source-target contributions
#'
#' The generalized weight share total is the Horvitz-Thompson total of a
#' variable derived on the *source* units:
#' `sum_i w_i y_i = sum_j I(j in S) / pi_j * z_j`, with
#' `z_j = sum_i (L_ji / L_i) y_i`.
#'
#' `z` depends on the variable being analyzed, so it cannot be formed in
#' advance. With one row per contribution, weighted by the recorded
#' coefficient times the source weight, survey forms `z` within each primary
#' sampling unit for any variable. This is exact for any link structure, and
#' requires no condition on the number of source units linked to a target.
#'
#' The rows of the result are contributions, not target units, so there are
#' more of them than the transformation returned. No estimate is affected: a
#' total sums the same terms, and a mean's denominator is the estimated size
#' of the target population either way.
#' @noRd
svydesign_from_shared_weights <- function(
  x,
  nest,
  method,
  systematic_variance,
  dots,
  call = caller_env()
) {
  if (!is_null(method)) {
    abort_method_not_twophase(call)
  }
  if ("pps" %in% names(dots)) {
    abort_samplyr(
      c(
        "{.arg pps} must not be given for the result of
         {.fn share_weights}.",
        "i" = "A matrix of joint inclusion probabilities is indexed by the
               rows of the source sample, and {.fn as_svydesign} exports one
               row per contribution of a source unit to a target unit.",
        "i" = "Use {.fn as_svrepdesign}, which replicates the source design
               and applies the weight sharing in each replicate."
      ),
      class = "samplyr_error_share_weights_pps",
      call = call
    )
  }

  record <- prepare_weight_share_record(
    attr(x, "metadata")$weight_share,
    "A linearized export",
    call = call
  )
  check_weight_share_alignment(x, "as_svydesign", call = call)
  pos <- align_share_rows(x, record, "as_svydesign", call = call)

  source_sample <- record$source_sample
  survey_validate_phase_support(
    source_sample,
    allow_twophase = FALSE,
    fn_name = "as_svydesign",
    message = shared_twophase_source_message(),
    class = "samplyr_error_share_weights_twophase_source",
    call = call
  )

  target <- as.data.frame(x)[pos, , drop = FALSE]
  # Only the names execution writes are samplyr's, as in execute().
  carried <- setdiff(names(target), samplyr_reserved_names(names(target)))

  # Generated source columns avoid the target columns included in the result.
  parts <- share_contribution_frame(
    source_sample,
    systematic_variance,
    taken = carried,
    call = call
  )
  operator <- record$operator
  represented_source <- unique(operator$source_row)
  missing_source <- setdiff(seq_len(nrow(source_sample)), represented_source)
  warn_share_unlinked(length(missing_source), call = call)
  clash <- intersect(carried, parts$design_vars)
  if (length(clash) > 0) {
    abort_samplyr(
      c(
        "Each target column must have a name different from the design
         columns of the source sample.",
        "x" = "{.field {clash}} {?is a target column and a design
               column/are target columns and design columns} of the source
               sample.",
        "i" = "{.fn as_svydesign} exports the design of the source sample,
               and {cli::qty(length(clash))}{?this column contains/these
               columns contain} its strata, its sampling units or its
               population sizes.",
        "i" = "Rename the target
               {cli::qty(length(clash))}column{?s} before
               {.fn share_weights}."
      ),
      class = "samplyr_error_share_weights_columns",
      call = call
    )
  }

  expanded <- parts$df[operator$source_row, , drop = FALSE]
  expanded[carried] <- target[operator$target_row, carried, drop = FALSE]
  expanded[[".weight"]] <- operator$share *
    source_sample[[".weight"]][operator$source_row]
  # Source units found empty or linked to no target keep a zero row.
  zero <- seq_len(nrow(parts$df)) > nrow(source_sample)
  zero[missing_source] <- TRUE
  if (any(zero)) {
    rows <- parts$df[zero, , drop = FALSE]
    rows[carried] <- vctrs::vec_init(target[carried], sum(zero))
    rows$.weight <- 0
    expanded <- vctrs::vec_rbind(expanded, rows)
  }
  rownames(expanded) <- NULL

  # As in every one-phase export, a census of the source is restated.
  result <- survey_svydesign(
    c(
      list(
        ids = parts$ids,
        strata = parts$strata,
        weights = stats::as.formula("~.weight"),
        fpc = parts$fpc,
        data = expanded,
        nest = nest
      ),
      dots
    ),
    call = call
  )

  result <- record_systematic_variance(
    result,
    parts$systematic_stages,
    parts$systematic_variance,
    "srswor"
  )
  attr(result, "samplyr_weight_share") <- list(
    algorithm = record$algorithm,
    version = record$version,
    within_mode = record$within_mode,
    n_source_rows = nrow(source_sample),
    n_contributions = length(operator$share)
  )
  report_share_coverage(
    result,
    union_share_coverage(list(record)),
    where = " from this frame",
    call = call
  )
}

#' The source design, resolved before the rows are expanded
#'
#' `spec_survey_ids()` returns `~1` for an unclustered design, meaning every
#' row is a primary sampling unit, and synthesizes an element identifier as a
#' row counter. Either one computed *after* expansion would make each
#' contribution a separate unit and split the variance into pieces that are not
#' independent. The identifiers are therefore resolved on the source sample
#' and copied through the expansion, and an unclustered design is given an
#' explicit source-unit identifier instead of `~1`. Every added column has a
#' name absent from the source sample and from `taken`, the target columns
#' copied into the expansion.
#' @noRd
share_contribution_frame <- function(
  source_sample,
  systematic_variance,
  taken = character(0),
  call = caller_env()
) {
  rlang::local_error_call(call)
  design <- get_design(source_sample)
  stages <- get_stages_executed(source_sample)
  df <- export_rows(source_sample, design, stages, call = call)

  systematic_stages <- systematic_approximated_stages(
    design,
    stages,
    df,
    sample = source_sample
  )
  check_systematic_variance(
    systematic_stages,
    systematic_variance,
    approximation = "srswor"
  )

  spec <- export_stage_spec(df, design, stages)
  id_info <- spec_survey_ids(spec, df, taken = taken, call = call)
  df <- id_info$df
  ids <- survey_ids_formula(id_info$id_vars)
  strata <- spec_survey_strata(
    spec,
    df,
    id_info$stage_indices,
    taken = taken
  )
  df <- strata$df
  fpc <- survey_fpc_info(
    df,
    design,
    stages,
    id_info$stage_indices,
    taken = taken
  )
  df <- fpc$df

  # Row expansion invalidates source-indexed Poisson and PPS variance terms.
  kinds <- vapply(spec$stage, function(e) e$kind, character(1))
  poisson_first <- identical(kinds[[1]], "rs_poisson")
  if (poisson_first || any(kinds == "pps_wor")) {
    kind <- if (poisson_first) {
      "a first stage of random size"
    } else {
      "a stage with an unequal-probability variance without replacement"
    }
    abort_samplyr(
      c(
        "{.fn as_svydesign} cannot export the result of {.fn share_weights}
         when the source design has {kind}.",
        "i" = "The variance of this source design uses terms indexed by the
               rows of the source sample, and {.fn as_svydesign} exports one
               row per contribution of a source unit to a target unit.",
        "i" = "Use {.fn as_svrepdesign}, which replicates the source design
               and applies the weight sharing in each replicate."
      ),
      class = "samplyr_error_share_weights_source_design",
      call = call
    )
  }

  resolved <- survey_resolve_pps(
    df = df,
    design = design,
    stages_executed = stages,
    fpc = fpc,
    user_pps = NULL
  )
  df <- resolved$df
  fpc <- resolved$fpc

  # Expanded contributions cannot use `ids = ~1`.
  if (length(id_info$id_vars) == 0L) {
    unit_col <- free_name(c(names(df), taken), ".source_unit")
    df[[unit_col]] <- df[[".sample_id"]]
    ids <- survey_formula_from_vars(unit_col)
  }

  list(
    df = df,
    ids = ids,
    strata = strata$formula,
    fpc = fpc$formula,
    design_vars = unique(c(
      all.vars(ids),
      all.vars(strata$formula),
      all.vars(fpc$formula)
    )),
    systematic_stages = systematic_stages,
    systematic_variance = systematic_variance
  )
}

#' Generic replicate types omit the variance of a random sample size
#'
#' `subset` is `TRUE` when the call restricts the export with `stages`, which
#' none of the three types that include this variance accepts.
#' @noRd
poisson_replicates_problem <- function(stage = NA_integer_, subset = FALSE) {
  problem(
    "samplyr_error_poisson_replicates",
    c(
      "{.fn as_svrepdesign} requires {.code type = \"rwyb\"},
       {.code \"gen_boot\"} or {.code \"fay_gen_rep\"} for a stage drawn with
       a random-size method, such as Poisson or Bernoulli sampling.",
      "x" = "The other replicate types omit the variance of the random sample
             size.",
      "i" = if (subset) {
        "These three types require every stage, so call
         {.fn as_svrepdesign} without {.arg stages}."
      },
      "i" = "{.fn variance_estimators} lists the supported types."
    ),
    "The variance of a random sample size is omitted by generic replicates",
    stage = stage
  )
}

#' Stop with an error when survey cannot convert to replicate weights
#'
#' An error of samplyr's own passes through unchanged, naming the public call.
#' @noRd
abort_svrep_conversion_failed <- function(e, call) {
  if (inherits(e, "samplyr_error")) {
    e$call <- rlang::catch_cnd(
      abort_samplyr("", class = class(e)[1L], call = call)
    )$call
    stop(e)
  }
  abort_samplyr(
    c(
      "{.fn as_svrepdesign} could not convert the design to replicate
       weights.",
      "x" = "{conditionMessage(e)}"
    ),
    class = "samplyr_error_svrep_conversion_failed",
    call = call
  )
}

#' Stop with an error on `method` outside a two-phase export
#' @noRd
abort_method_not_twophase <- function(call = caller_env()) {
  abort_samplyr(
    "{.arg method} must be given only for a two-phase sample.",
    call = call,
    class = "samplyr_error_survey_argument"
  )
}
