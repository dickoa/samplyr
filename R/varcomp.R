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

#' Refuse anything in varcomp()'s dots but the outcome formula
#'
#' `varcomp()` inherits its `...` from the generic, where the outcome is
#' positional, and forwards nothing. Its own `strata` and `estimator` follow the
#' `...` and are therefore matched exactly, so `strat = ~region` lands in `...`,
#' is ignored, and a stratified decomposition comes back unstratified with no
#' sign that anything was dropped.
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
        "{.fn varcomp} takes the outcome formula, then {.arg strata} and
         {.arg estimator} by name."
      )
    }
    abort_samplyr(
      c(
        "{.fn varcomp} received an unexpected argument.",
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
        "{.fn varcomp} takes one outcome formula, not {length(dots)}.",
        "i" = "To estimate components by stratum, name the argument:
               {.code varcomp(x, ~y, strata = ~region)}."
      ),
      class = "samplyr_error_unnamed_argument",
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
        "i" = "The decomposition assumes nested stages. Phase sampling
               is not a stage. Estimate components on each phase
               separately."
      ),
      class = "samplyr_error_varcomp_two_phase"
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
          "{.fn varcomp} takes the outcome as a one-sided formula:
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
      "Pass the outcome as a one-sided formula: {.code varcomp(x, ~y)}.",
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
        "{.fn varcomp} needs a clustered sample.",
        "i" = "The decomposition estimates between- and within-cluster
               components. This sample has no {.fn cluster_by} stage."
      ),
      class = "samplyr_error_varcomp_unclustered"
    )
  }
  if (length(clustered) > 2) {
    abort_samplyr(
      c(
        "{.fn varcomp} decomposes at most 3 stages (2 clustered stages
         above the elements). This sample has {length(clustered)}.",
        "i" = "Estimate components for the top stages and fold deeper
               stages into a design effect."
      ),
      class = "samplyr_error_varcomp_stages"
    )
  }
  stage_key <- function(k) {
    # WR/PMR occurrences are keyed by draw index, qualified by their pool.
    draw_col <- stage_column("draw", k)
    if (
      is_multi_hit_method(design$stages[[k]]$draw_spec) &&
        draw_col %in% names(x)
    ) {
      vars <- c(
        intersect(collect_ancestor_cluster_vars(design, k), names(x)),
        intersect(design$stages[[k]]$strata$vars, names(x)),
        draw_col
      )
      if (length(vars) == 1L) {
        return(x[[draw_col]])
      }
      return(make_group_key(x, vars))
    }
    vars <- unique(c(
      intersect(collect_ancestor_cluster_vars(design, k), names(x)),
      design$stages[[k]]$clusters$vars
    ))
    if (length(vars) == 1L) x[[vars]] else make_group_key(x, vars)
  }
  stage_ids <- lapply(clustered, stage_key)
  psu_key <- stage_ids[[1]]
  if (!any(duplicated(psu_key))) {
    abort_samplyr(
      c(
        "{.fn varcomp} needs elements below the first-stage clusters.",
        "i" = "Every row is its own cluster here, so within-cluster
               components are undefined."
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
        "The first stage holds certainty selections. {.fn varcomp}
         covers probability PSUs only.",
        "i" = "Self-representing PSUs contribute no between-PSU
               variance and act as their own strata. Estimate the
               components on a design without certainty selections,
               and handle the certainty stratum separately."
      ),
      class = "samplyr_error_varcomp_certainty"
    )
  }

  # Within-PSU weights multiply stages below stage 1. Under two clustered
  # stages, svyplan takes the second's and the element stage's apart.
  later <- stages_executed[-1]
  weight_of <- function(stages) {
    if (length(stages) == 0L) {
      return(rep(1, nrow(x)))
    }
    Reduce(`*`, lapply(stages, function(k) x[[stage_column("weight", k)]]))
  }
  w_within <- if (length(clustered) == 2L) {
    cbind(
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
        "The first stage is stratified by
         {.var {design_strata}}. A {.arg strata} argument would cross
         two stratifications.",
        "i" = "Design strata are picked up automatically. For other
               splits, derive per-domain samples and estimate each."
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
  }

  # A between-cluster component needs two first-stage clusters per stratum.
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
        "{.fn varcomp} needs at least two first-stage clusters.",
        "x" = "The sample holds one, which has no between-cluster variance."
      ),
      class = "samplyr_error_varcomp_single_psu"
    )
  }
  if (length(single)) {
    abort_samplyr(
      c(
        "{.fn varcomp} needs at least two first-stage clusters in each
         stratum.",
        "x" = "{cli::qty(single)}Strat{?um/a} {.val {single}} hold{?s/}
               one, which has no between-cluster variance.",
        "i" = if (is_null(design_strata)) {
          "Merge {cli::qty(single)}{?that stratum/those strata} with a
           neighbor in {.arg strata}."
        } else {
          "Draw at least two clusters in each stratum, or estimate the
           components on a design whose strata each hold two."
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
        "Stage-1 weights vary within a first-stage cluster. The design
         columns are inconsistent.",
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
