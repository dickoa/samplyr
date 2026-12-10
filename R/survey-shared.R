#' Replicate weights for a sample whose weights were shared
#'
#' The ordering is the whole content of this function. Weight sharing is
#' linear in the source weights, so the recorded operator can be applied to a
#' replicate weight system exactly as it is applied to the base weights. What
#' it cannot do is act on replicate weights that were built from the target
#' rows: those rows were never sampled, and resampling them would describe a
#' selection that did not happen.
#'
#' So the source sample is replicated first, by its own design and through the
#' ordinary path, and the transformation is applied inside every replicate.
#' Every restriction the source export carries (unequal probability, Poisson,
#' systematic, balanced, spatial) reaches the user from that call, because it
#' is that call: sharing weights makes no replicate method more exact.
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
        "{.fn as_svrepdesign} cannot replicate a shared sample with no
         rows.",
        "x" = "No selected source unit is linked to a target, so the
               replicates have no row to carry their weights.",
        "i" = "{.fn as_svydesign} keeps each source unit as a zero row, and
               gives the estimates of zero their variance of zero."
      ),
      class = "samplyr_error_svrep_conversion_failed",
      call = call
    )
  }
  # Restore target rows to the operator's recorded order.
  pos <- align_share_rows(x, record, "as_svrepdesign", call = call)

  # Refuse unsupported shared-weight replication here.
  # The generalized replicates carry a two-phase source.
  survey_validate_phase_support(
    record$source_sample,
    allow_twophase = type %in% genrep_types,
    fn_name = "as_svrepdesign",
    advice = shared_twophase_source_advice(),
    class = "samplyr_error_share_weights_twophase_source",
    call = call
  )

  source_rep <- rlang::exec(
    as_svrepdesign,
    record$source_sample,
    type = type,
    systematic_variance = systematic_variance,
    !!!dots
  )

  # The zero rows of empty units follow the source rows and reach no target.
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

  # Carry the source approximation flag to target rows.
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
#' recorded. The generalized types list a sample's rows in draw order, by
#' `.sample_id`, so there each source row is found by its id, and a row
#' that cannot be found is refused rather than read by position. The other
#' types, and a source whose ids do not identify its rows, keep the
#' source's own order.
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
        "The replicate export cannot match its source rows to the recorded
         weight sharing.",
        "x" = "The {.val {type}} replicates list the source's rows by
               {.field .sample_id}, and some source rows were not found
               there once each."
      ),
      class = "samplyr_error_weight_share_misaligned",
      call = call
    )
  }
  at
}

#' Say what the export does with source units linked to no target
#'
#' A zero row keeps an unlinked source unit in the variance as a zero total
#' and needs `na.rm = TRUE`.
#' @noRd
warn_share_unlinked <- function(n_zero, call = caller_env()) {
  if (n_zero > 0L) {
    warn_samplyr(
      c(
        "{n_zero} selected source unit{?s} {?is/are} linked to no target, so
         the export adds a zero row for {?it/each}.",
        "i" = "A zero row has weight 0, so totals and counts are unchanged,
               and it keeps the unit in the variance as a zero total.",
        "i" = "Its target variables hold {.code NA}, so estimates need
               {.code na.rm = TRUE}."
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
#' advance. Expanding one row per contribution instead, weighted by the
#' recorded coefficient times the source weight, makes survey form `z` inside
#' each primary sampling unit for whatever variable it is given. That is exact
#' for any link structure, and needs no condition on how many source units
#' reach a target, which is what an earlier draft's cluster-level shortcut
#' would have required.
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
        "{.arg pps} describes the source sample, not its contributions.",
        "i" = "A joint-probability matrix is indexed by the rows of the
               sample it was computed for, and this export expands one row
               per source-target contribution.",
        "i" = "Use {.fn as_svrepdesign}, which replicates the source design
               and applies the sharing inside every replicate."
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
    advice = shared_twophase_source_advice(),
    class = "samplyr_error_share_weights_twophase_source",
    call = call
  )

  target <- as.data.frame(x)[pos, , drop = FALSE]
  # Only the names execution writes are samplyr's, as in execute().
  carried <- setdiff(names(target), samplyr_reserved_names(names(target)))

  # Generated source columns avoid the target columns carried alongside.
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
        "A target column has the name of a source design column.",
        "x" = "Conflicting: {.field {clash}}.",
        "i" = "The exported design describes the source selection, and these
               names carry its strata, its units or its population counts.
               Rename the target columns before sharing."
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

  # As every one-phase export, so a census of the source is restated.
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
#' The order is the whole of it. `spec_survey_ids()` returns `~1` for an
#' unclustered design, meaning every row is a primary sampling unit, and
#' synthesizes an element identifier as a row counter. Either one computed
#' *after* expansion would make each contribution its own unit and split the
#' variance into pieces that are not independent. So the identifiers are
#' resolved on the source sample and carried through the expansion, and an
#' unclustered design is given an explicit source-unit identifier rather than
#' left at `~1`. Every column added takes a name free in the source sample
#' and in `taken`, the target columns the expansion carries.
#' @noRd
share_contribution_frame <- function(
  source_sample,
  systematic_variance,
  taken = character(0),
  call = caller_env()
) {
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
      "A random-size"
    } else {
      "An unequal-probability"
    }
    abort_samplyr(
      c(
        "{kind} source design cannot be linearized through its
         contributions.",
        "i" = "Its variance comes from a structure indexed by the rows of the
               source sample, and this export expands one row per
               source-target contribution, so those rows are no longer the
               units that were selected.",
        "i" = "Use {.fn as_svrepdesign}, which replicates the source design
               and applies the sharing inside every replicate."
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

#' Generic replicates do not represent a Poisson sample-size variance
#' @noRd
poisson_replicates_problem <- function(stage = NA_integer_) {
  problem(
    "samplyr_error_poisson_replicates",
    c(
      "Generic replicate methods do not represent Poisson sample-size variance.",
      "i" = "Use {.code as_svrepdesign(x, type = \"rwyb\")} for independent Poisson sampling."
    ),
    "Generic replicates do not represent a Poisson sample-size variance",
    stage = stage
  )
}

#' Refuse a replicate conversion that survey could not make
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
      "{.fn as_svrepdesign} failed to convert this design to replicate weights.",
      "x" = "{conditionMessage(e)}"
    ),
    class = "samplyr_error_svrep_conversion_failed",
    call = call
  )
}

#' Refuse `method` outside a two-phase conversion
#' @noRd
abort_method_not_twophase <- function(call = caller_env()) {
  abort_samplyr(
    "{.arg method} is only valid when converting a two-phase sample.",
    call = call,
    class = "samplyr_error_survey_argument"
  )
}
