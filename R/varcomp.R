#' Evaluate a varcomp() formula on the sample
#'
#' The expression is evaluated, as svyplan's `varcomp()` evaluates it, so
#' `~log(y)` is the log of `y`. Every variable it names must be a column of
#' the sample, so that one missing from the sample is not read from the
#' calling environment instead.
#' @noRd
varcomp_formula_values <- function(fml, x, what, call = caller_env()) {
  data <- as.data.frame(x)
  vars <- all.vars(fml)
  missing <- setdiff(vars, names(data))
  if (length(vars) == 0L || length(missing) > 0L) {
    abort_samplyr(
      c(
        "{what} must be computed from columns of the sample.",
        "x" = if (length(missing) > 0L) {
          "Not in the sample: {.var {missing}}."
        } else {
          "The formula names no column."
        }
      ),
      class = "samplyr_error_varcomp_formula",
      call = call
    )
  }
  values <- tryCatch(
    rlang::eval_tidy(rlang::f_rhs(fml), data = data, env = rlang::f_env(fml)),
    error = function(e) {
      abort_samplyr(
        c(
          "{what} could not be computed on the sample.",
          "x" = "{conditionMessage(e)}"
        ),
        class = "samplyr_error_varcomp_formula",
        call = call
      )
    }
  )
  if (length(values) != nrow(data)) {
    abort_samplyr(
      "{what} must give one value per row of the sample, not
       {length(values)}.",
      class = "samplyr_error_varcomp_formula",
      call = call
    )
  }
  values
}

#' Stop with an error for any argument in the dots of varcomp() except the
#' outcome formula
#'
#' `varcomp()` inherits its `...` from the generic, where the outcome is
#' positional, and forwards nothing. Its `strata` and `estimator` arguments
#' follow the `...` and are therefore matched exactly, so `strat = ~region`
#' is captured by `...` and ignored, and a stratified decomposition is
#' returned unstratified with no message that anything was dropped.
#'
#' @param dots The caller's `...`, captured with `enquos()`. Names are read
#'   without forcing the values.
#' @noRd
check_varcomp_dots <- function(dots, call = rlang::caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  named <- which(nzchar(nms))
  if (length(named) > 0) {
    suggestion <- suggest_reserved_arg(
      nms[[named[[1]]]],
      c("strata", "estimator")
    )
    advice <- if (!is_null(suggestion)) {
      cli::format_inline("Did you mean {.arg {suggestion}}?")
    } else {
      cli::format_inline(
        "The arguments of {.fn varcomp} are the outcome formula, then
         {.arg strata} and {.arg estimator}, given by name."
      )
    }
    abort_samplyr(
      c(
        "{.fn varcomp} does not accept one of the arguments given.",
        "x" = cli_literal(cli::format_inline(
          "{.arg {nms[[named[[1]]]]}} is not an argument of {.fn varcomp}."
        )),
        "i" = advice
      ),
      class = "samplyr_error_unknown_argument",
      call = call
    )
  }

  if (length(dots) > 1L) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires one outcome formula.",
        "x" = "{length(dots)} unnamed arguments were given.",
        "i" = "Give the other arguments by name, as in
               {.code varcomp(x, ~y, strata = ~region)}."
      ),
      class = "samplyr_error_unnamed_argument",
      call = call
    )
  }

  invisible(NULL)
}

#' Columns that identify the units of a clustered stage in varcomp()
#'
#' With replacement or minimum replacement, each hit is a unit, identified by
#' its draw index within the pool.
#' @noRd
varcomp_stage_vars <- function(x, design, k) {
  above <- intersect(collect_ancestor_cluster_vars(design, k), names(x))
  draw_col <- stage_column("draw", k)
  if (
    is_multi_hit_method(design$stages[[k]]$draw_spec) && draw_col %in% names(x)
  ) {
    strata <- intersect(design$stages[[k]]$strata$vars, names(x))
    return(c(above, strata, draw_col))
  }
  unique(c(above, design$stages[[k]]$clusters$vars))
}

#' Stop or warn when a selected cluster has no rows in the sample
#'
#' The estimated total of such a cluster is zero. The components of a total
#' need this zero, so they are an error. Those of a ratio are the components
#' of the clusters with rows, so they give a warning, except when every stage
#' concerned has `on_empty = "silent"`.
#' @param clustered The executed clustered stages, one or two.
#' @noRd
check_varcomp_empty_units <- function(
  x,
  design,
  clustered,
  estimator,
  call = caller_env()
) {
  check_empty_parent_rows(x, call = call)
  df <- as.data.frame(x)
  records <- c(
    sample_empty_parents(x),
    sample_empty_parents(x, "empty_pools")
  )
  n_empty <- list()
  silent <- TRUE
  for (r in records) {
    k <- max(clustered[clustered < r$stage], 0L)
    if (k == 0L) {
      next
    }
    vars <- union(
      varcomp_stage_vars(x, design, k),
      intersect(draw_columns(clustered[clustered <= k]), names(df))
    )
    n <- sum(!vctrs::vec_in(r$rows[vars], df[vars]))
    if (n > 0L) {
      level <- as.character(k)
      n_empty[[level]] <- (n_empty[[level]] %||% 0L) + n
      on_empty <- design$stages[[r$stage]]$draw_spec$on_empty
      silent <- silent && identical(on_empty, "silent")
    }
  }
  if (length(n_empty) == 0L) {
    return(invisible(NULL))
  }

  counts <- vapply(
    names(n_empty),
    function(k) {
      cli::format_inline(
        "In {stage_token(design, as.integer(k))}, {n_empty[[k]]} selected
         cluster{?s} {?has/have} no rows in the sample."
      )
    },
    character(1)
  )
  counts <- stats::setNames(cli_literal(counts), rep("x", length(counts)))
  if (identical(estimator, "expansion")) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires rows in every selected cluster to estimate the
         components of a total.",
        counts,
        "i" = "The estimated total of such a cluster is zero. Without it, the
               variance between clusters is too small.",
        "i" = "For a mean or a proportion, use
               {.code estimator = \"ratio\"}."
      ),
      class = "samplyr_error_varcomp_empty_units",
      call = call
    )
  }
  if (!silent) {
    warn_samplyr(
      c(
        "The components from {.fn varcomp} describe the clusters with rows
         only.",
        counts,
        "i" = "A number of clusters planned from them, as with
               {.fn svyplan::n_cluster}, counts clusters with rows. Select more
               to allow for clusters without rows.",
        "i" = "With {.code on_empty = \"silent\"} in {.fn draw}, this warning
               is not given."
      ),
      class = "samplyr_warning_varcomp_empty_units",
      call = call
    )
  }
  invisible(NULL)
}

#' @rdname varcomp.tbl_sample
#' @references
#' Hansen, M. H., Hurwitz, W. N. and Madow, W. G. (1953). *Sample Survey
#' Methods and Theory*, vol. 1. Wiley.
#'
#' Valliant, R., Dever, J. A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*, 2nd ed., ch. 9. Springer.
#'
#' @family diagnostics
#' @export
varcomp.tbl_sample <- function(
  x,
  ...,
  strata = NULL,
  estimator = c("expansion", "ratio")
) {
  check_single_replicate(x, "varcomp")
  check_sample_unmodified(x, "varcomp")
  check_reserve_settled(x, "varcomp", action = "decompose the variance of")
  check_no_dispositions(x, "varcomp", "decompose the variance of")
  check_weight_contract_varcomp(x, "varcomp")
  check_sample_has_rows(x, "varcomp")

  if (!is_null(sample_prev_phase(x))) {
    abort_samplyr(
      c(
        "{.fn varcomp} does not support two-phase samples.",
        "i" = "The decomposition is of nested stages, and the selection of a
               phase is not a stage of the earlier phase."
      ),
      class = "samplyr_error_varcomp_twophase"
    )
  }

  quos <- enquos(...)
  check_varcomp_dots(quos)
  estimator <- with_error_class(
    rlang::arg_match(estimator),
    "samplyr_error_varcomp_argument"
  )

  # Force dots here so a positional outcome gets a contract error, not lookup.
  outcome_label <- if (length(quos) >= 1) as_label(quos[[1]]) else ""
  # Capture the caller before entering the handler frame.
  vc_frame <- environment()
  dots <- tryCatch(
    list(...),
    error = function(e) {
      abort_samplyr(
        c(
          "The outcome of {.fn varcomp} must be a one-sided formula, as in
           {.code varcomp(x, ~y)}.",
          "x" = "{.code {outcome_label}} could not be evaluated:
                 {conditionMessage(e)}",
          "i" = "A bare column name is not a formula. Write
                 {.code ~{outcome_label}}."
        ),
        class = "samplyr_error_varcomp_formula",
        call = vc_frame
      )
    }
  )

  fml <- if (length(dots) >= 1) dots[[1]] else NULL
  if (!inherits(fml, "formula") || length(fml) != 2L) {
    abort_samplyr(
      "The outcome of {.fn varcomp} must be a one-sided formula, as in
       {.code varcomp(x, ~y)}.",
      class = "samplyr_error_varcomp_formula"
    )
  }
  y <- varcomp_formula_values(fml, x, "The outcome")
  if (!is.numeric(y) && !is.logical(y)) {
    abort_samplyr(
      "The outcome must be numeric.",
      class = "samplyr_error_varcomp_formula"
    )
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  k1 <- stages_executed[1]

  # Use ancestor-qualified clusters as decomposition levels.
  clustered <- stages_executed[vapply(
    stages_executed,
    function(k) !is_null(design$stages[[k]]$clusters),
    logical(1)
  )]
  if (length(clustered) == 0) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires a sample with a stage declared with
         {.fn cluster_by}.",
        "i" = "The decomposition estimates components between and within
               clusters."
      ),
      class = "samplyr_error_varcomp_unclustered"
    )
  }
  if (length(clustered) > 2) {
    abort_samplyr(
      c(
        "{.fn varcomp} accepts at most two stages declared with
         {.fn cluster_by}, which give components of three stages with the
         elements.",
        "x" = "The sample has {length(clustered)} such stages."
      ),
      class = "samplyr_error_varcomp_stages"
    )
  }
  stage_ids <- lapply(clustered, function(k) {
    vars <- varcomp_stage_vars(x, design, k)
    if (length(vars) == 1L) x[[vars]] else make_group_key(x, vars)
  })
  check_varcomp_empty_units(x, design, clustered, estimator)

  psu_key <- stage_ids[[1]]
  if (!any(duplicated(psu_key))) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires several elements in some first-stage
         clusters.",
        "x" = "Each row of the sample is a separate first-stage cluster, so
               the components within clusters are not defined."
      ),
      class = "samplyr_error_varcomp_unclustered"
    )
  }

  spec1 <- design$stages[[k1]]$draw_spec
  equal_prob <- spec1$method %in%
    equal_prob_methods ||
    identical(spec1$method_variance, "srs") ||
    (is_balanced_method(spec1) && is_null(spec1$mos))

  # Certainty PSUs contribute no between-PSU component and are not normalized.
  cert_col <- stage_column("certainty", k1)
  if (cert_col %in% names(x) && any(x[[cert_col]])) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires a first stage without certainty
         selections.",
        "x" = "A PSU selected with certainty contributes no variance
               between PSUs.",
        "i" = "To estimate the components from the PSUs selected outside
               certainty, pass their rows to {.fn svyplan::varcomp} with
               their first-stage shares in {.arg prob} and, when elements
               were subsampled within PSUs, the weights below stage 1 in
               {.arg weights}."
      ),
      class = "samplyr_error_varcomp_certainty"
    )
  }

  # Within-PSU weights multiply stages below stage 1. Under two clustered
  # stages, svyplan separates the second stage from the element stage.
  later <- stages_executed[-1]
  weight_of <- function(stages) {
    if (length(stages) == 0L) {
      return(rep(1, nrow(x)))
    }
    Reduce(`*`, lapply(stages, function(k) x[[stage_column("weight", k)]]))
  }
  w_within <- if (length(clustered) == 2L) {
    list(
      weight_of(later[later <= clustered[2]]),
      weight_of(later[later > clustered[2]])
    )
  } else {
    weight_of(later)
  }

  # Stage-1 strata (design) or the user's stratification, not both.
  strata_vec <- NULL
  design_strata <- design$stages[[k1]]$strata$vars
  if (!is_null(strata) && !is_null(design_strata)) {
    abort_samplyr(
      c(
        "{.arg strata} can be given only when the first stage is not
         stratified.",
        "x" = "The first stage is stratified by {.var {design_strata}}, and
               the components are estimated by design stratum."
      ),
      class = "samplyr_error_varcomp_strata"
    )
  }
  if (!is_null(design_strata)) {
    strata_vec <- if (length(design_strata) == 1L) {
      x[[design_strata]]
    } else {
      make_group_key(x, design_strata)
    }
  } else if (!is_null(strata)) {
    if (!inherits(strata, "formula") || length(strata) != 2L) {
      abort_samplyr(
        "{.arg strata} must be a one-sided formula, such as {.code ~region}.",
        class = "samplyr_error_varcomp_formula"
      )
    }
    strata_vec <- varcomp_formula_values(strata, x, "{.arg strata}")
    if (any(tapply(strata_vec, psu_key, function(v) length(unique(v))) > 1L)) {
      abort_samplyr(
        c(
          "{.arg strata} must be constant within each first-stage cluster.",
          "x" = "A first-stage cluster has rows in more than one stratum."
        ),
        class = "samplyr_error_varcomp_strata"
      )
    }
  }

  # A between-cluster component requires two first-stage clusters per stratum.
  psu_stratum_label <- if (!is_null(design_strata)) {
    key_labels(x, design_strata)
  } else if (!is_null(strata_vec)) {
    value_text(strata_vec)
  } else {
    rep("", nrow(x))
  }
  n_psu <- tapply(psu_key, psu_stratum_label, function(k) length(unique(k)))
  single <- names(n_psu)[n_psu < 2L]
  if (length(single) && is_null(strata_vec)) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires at least two first-stage clusters.",
        "x" = "The sample has one, and one cluster gives no variance between
               clusters."
      ),
      class = "samplyr_error_varcomp_single_psu"
    )
  }
  if (length(single)) {
    abort_samplyr(
      c(
        "{.fn varcomp} requires at least two first-stage clusters in each
         stratum.",
        "x" = "{cli::qty(single)}Strat{?um/a} {.val {single}} {?has/have}
               one, and one cluster gives no variance between clusters.",
        "i" = if (is_null(design_strata)) {
          "In {.arg strata}, merge {cli::qty(single)}{?that stratum/those
           strata} with a neighboring stratum."
        } else {
          "Select at least two clusters in each stratum."
        }
      ),
      class = "samplyr_error_varcomp_single_psu"
    )
  }

  # Recover unequal-probability stage-1 shares from stage weights.
  prob <- NULL
  if (!equal_prob) {
    pi1 <- 1 / x[[stage_column("weight", k1)]]
    spread_in_psu <- tapply(pi1, psu_key, function(v) diff(range(v)))
    if (any(spread_in_psu > 1e-9 * max(pi1))) {
      abort_samplyr(
        c(
          "The stage-1 weights must be constant within each first-stage
           cluster.",
          "x" = "They vary within a cluster, so the sample was modified after
                 {.fn execute}."
        ),
        class = "samplyr_error_modified_sample"
      )
    }
    first_of_psu <- !duplicated(psu_key)
    psu_pi <- pi1[first_of_psu]
    psu_stratum <- if (is_null(strata_vec)) {
      rep("all", sum(first_of_psu))
    } else {
      as.character(strata_vec)[first_of_psu]
    }
    share <- psu_pi / stats::ave(psu_pi, psu_stratum, FUN = sum)
    prob <- share[match(psu_key, psu_key[first_of_psu])]
  }

  svyplan::varcomp(
    y,
    stage_id = stage_ids,
    prob = prob,
    weights = w_within,
    strata = strata_vec,
    estimator = estimator
  )
}
