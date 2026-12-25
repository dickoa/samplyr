#' Define stratification
#'
#' @description
#' `stratify_by()` sets the stratification variables of the current stage,
#' and an optional allocation method. It comes before the [draw()] of the
#' stage, which specifies the selection within each stratum.
#'
#' The meaning of a scalar `n` in [draw()] depends on `alloc`.
#' - With no `stratify_by()`, `n = 5` selects 5 units.
#' - With `stratify_by()` and no `alloc`, it selects 5 units in each
#'   stratum.
#' - With `stratify_by(alloc = )`, it selects 5 units in all, allocated to
#'   the strata.
#' - At a later stage, the same rules apply within each selected parent
#'   unit.
#'
#' @param .data A `sampling_design` object (piped from [sampling_design()],
#'   [add_stage()], or [cluster_by()]), before the stage's `draw()`.
#' @param ... Stratification variables as bare column names, or as
#'   `.data[[v]]` for a name stored in a variable. Names stored in a character
#'   vector `v` are spliced with `!!!rlang::syms(v)`. The arguments here
#'   must be unnamed, because the arguments below are matched exactly, and
#'   a misspelled one (`allocc`) or one of another function (`n`) would
#'   otherwise be read as a variable.
#' @param alloc Character string naming the allocation method. With a
#'   method, `n` in [draw()] is the *total* sample size to allocate. One of:
#'   - `NULL` (default): no allocation, and `n` in `draw()` is *per
#'     stratum*.
#'   - `"equal"`: the total is split as evenly as integer rounding, `min_n`,
#'     `max_n` and the stratum populations allow, so the final sizes can
#'     differ.
#'   - `"proportional"`: proportional to the number of the stage's sampling
#'     units in each stratum, or to `importance` when it is supplied.
#'   - `"neyman"`: Neyman allocation, which requires `variance`.
#'   - `"optimal"`: allocation for cost and variance, which requires
#'     `variance` and `cost`.
#'   - `"power"`: power allocation, which requires `cv` and `importance`.
#'
#'   For a method without replacement, the size of a stratum is limited to
#' its population and the surplus is allocated to the other strata, so `"equal"`
#' on
#'   populations \eqn{(10, 490, 500)} with `n = 300` gives 10, 145 and 145,
#'   not 100 each. [execute()] reports it with a message.
#'
#'   Each input must be used by the method. `variance` is not accepted with
#'   `"proportional"`, `cost` with `"neyman"`, or any of
#'   `variance`, `cost`, `cv`, `importance` and `power` without `alloc`.
#' @param variance Stratum variances for Neyman or optimal allocation:
#'   a data frame with every stratification column (the join keys) and a
#'   `var` column, or, with a single stratification variable, a named
#'   numeric vector whose names are the values of the stratification column
#'   (for example `c(A = 1.2, B = 0.8)`).
#' @param cost Stratum costs for optimal allocation, in the same two forms
#'   as `variance` with a `cost` column.
#' @param cv Stratum coefficients of variation (\eqn{C_h}) for power
#'   allocation, in the same two forms as `variance` with a `cv` column.
#' @param importance A positive size per stratum (\eqn{X_h}), in the same
#'   two forms as `variance` with an `importance` column. `"proportional"`
#'   allocates in proportion to it, for example to the household total of
#'   each stratum, and power allocation uses it as the importance measure.
#' @param power Power exponent \eqn{q} for power allocation.
#'   Must satisfy \eqn{0 \le q \le 1}. With `alloc = "power"` and no
#'   `power`, 0.5 is used.
#' @param variance_strata Optional frame columns, bare or as `c(a, b)`,
#'   whose values group the design strata into the strata of the variance
#'   estimator, for a stage with too few units per stratum to estimate the
#'   variance within a stratum. The selection, the weights and the
#'   allocation do not change. The stage must be drawn with fixed counts
#'   without replacement, independently in each stratum, so not by the cube
#'   method or a registered method called once for all strata. The section
#'   "Variance strata" below gives the estimator and the checks.
#'
#' @return A modified `sampling_design` object with stratification specified.
#'
#' @details
#' # Equal allocation
#' Each stratum receives \eqn{n/H}{n/H} units, where \eqn{H} is the number of
#' strata.
#'
#' # Proportional allocation
#' Each stratum receives \eqn{n \times N_h/N}{n * N_h/N} units, where \eqn{N_h}
#' is the number of the stage's sampling units in stratum \eqn{h} and \eqn{N}
#' their total. At a clustered stage \eqn{N_h} counts PSUs, not the elements
#' inside them, and `mos` is not used in the allocation.
#'
#' With `importance`, each stratum receives \eqn{n \times X_h / \sum X_h}{n *
#' X_h / sum(X_h)} units instead, so the PSUs of a clustered stage can be
#' allocated in proportion to the households they contain. This gives the sizes
#' of power allocation with every \eqn{C_h = 1} and \eqn{q = 1}. A two-stage
#' plan allocated on the ultimate units, from [svyplan::n_alloc()] or
#' [svyplan::n_alloc_joint()] with a cluster model, is passed to [draw()]
#' directly.
#'
#' # Neyman allocation
#' Minimizes the variance for a fixed sample size. Each stratum receives
#' \eqn{n \times (N_h \times S_h) / \sum(N_h \times S_h)}{n * (N_h * S_h) /
#' sum(N_h * S_h)} units, where \eqn{S_h} is the standard deviation in the
#' stratum. At a clustered stage the units allocated are PSUs, so \eqn{S_h}
#' is the standard deviation of PSU totals.
#'
#' # Optimal allocation
#' Minimizes the variance for a fixed cost, or the cost for a fixed
#' variance. Each stratum receives \eqn{n \times (N_h \times S_h / \sqrt{C_h})
#' / \sum(N_h \times S_h / \sqrt{C_h})}{n * (N_h * S_h / sqrt(C_h)) /
#' sum(N_h * S_h / sqrt(C_h))} units, where \eqn{C_h} is the cost per unit in
#' stratum \eqn{h}.
#'
#' # Power allocation
#' A compromise allocation (Bankier 1988), with
#' \eqn{n_h \propto C_h \times X_h^q}{n_h proportional to C_h * X_h^q}, where
#' \eqn{C_h} is the coefficient of variation in the stratum, \eqn{X_h} an
#' importance measure, and \eqn{q \in [0, 1]}{0 <= q <= 1}.
#'
#' # Population bounds and redistribution
#' For an allocation method and a selection method without replacement, the
#' realized sizes satisfy \eqn{\sum_h n_h = n}{sum(n_h) = n} and
#' \eqn{0 \le n_h \le N_h}{0 <= n_h <= N_h} whenever the request is feasible,
#' and `min_n` and `max_n` add user-specified bounds. Methods with
#' replacement (`srswr`, `pps_multinomial`, `cube_wr`) and with minimum
#' replacement (`pps_chromy`, `pps_systematic_mr`) can select a unit more
#' than once, so the number of distinct units does not bound the draws, and
#' only `min_n` and `max_n` apply.
#'
#' A stratum that reaches a bound is fixed at it and removed, and the rest
#' of the total is allocated to the other strata with the factors of the
#' method (\eqn{N_h} for proportional,
#' \eqn{N_h \sqrt{S_h^2}}{N_h * sqrt(var_h)} for Neyman, and so on), so the
#' criterion of the method still holds. When every remaining stratum has a
#' factor of zero, the rest is split equally in stratum order.
#'
#' Real-valued targets are rounded to integers by largest remainder, which keeps
#' the total. Among strata with equal remainders, the larger target is rounded
#' up first, and strata still tied are taken in a fixed order of their labels,
#' the stratum order above. This order does not depend on the order of the
#' frame's rows or on the session locale, so the allocation is the same for a
#' permuted frame.
#'
#' Without replacement, a request for more units than the frame contains
#' allocates every unit,
#' and [execute()] warns (see [execution_conditions]). Bounds that make the
#' request impossible stop with an error.
#' Sizes given per stratum, through a scalar or named `n`, a `frac`, or a
#' data frame, are never reallocated. Without replacement, a size larger
#' than the population of its stratum is reduced to the population at
#' selection, with a warning, or stops with an error under
#' `draw(on_capped = "error")`.
#'
#' # Custom allocation
#' For sizes or rates chosen per stratum, pass [draw()] a data frame as `n`
#' or `frac`, with every stratification column and an `n` or `frac` column.
#'
#' # Variance strata
#' The variance within a stratum cannot be estimated from a single unit sampled
#' outside certainty. The collapsed strata estimator groups such strata and
#' reads the units of each variance stratum as one stratum drawn with
#' replacement (Wolter 2007, sec. 2.5). For a variance stratum \eqn{g} with
#' \eqn{n_g} units drawn outside certainty and weighted unit totals \eqn{t_i},
#' the export computes \deqn{v_g = \frac{n_g}{n_g - 1} \sum_i (t_i - \bar
#' t_g)^2}{v_g = n_g / (n_g - 1) * sum_i (t_i - tbar_g)^2} and the variance is
#' the sum of \eqn{v_g} over the variance strata.
#'
#' The bias of \eqn{v_g} is nonnegative. It grows with the differences
#' between the totals per sampled unit, \eqn{Y_h / n_h}, of the design
#' strata grouped together, where \eqn{Y_h} is the total of stratum \eqn{h}
#' and \eqn{n_h} its sample size (Wolter 2007, Corollary 2.5.1). Group
#' strata with similar expected totals per sampled unit, judged from the
#' frame and not from the units drawn (Valliant, Dever and Kreuter 2018,
#' sec. 15.5.3).
#'
#' The grouping is read from the frame before selection. [execute()],
#' [validate_frame()] and [variance_estimators()] with a frame stop with an
#' error when the columns are missing for a stratum with units drawn
#' outside certainty, when they vary within such a stratum, or when a
#' variance stratum has fewer than two units drawn outside certainty. A
#' stratum selected in full has no units drawn and needs no value. A unit
#' with an inclusion probability of one, by a certainty rule or by its
#' size, counts as selected with certainty. A stratum with two units drawn
#' or more can also be collapsed, with a message.
#'
#' At a later stage, a value groups the strata of one parent unit, so the
#' same value in two parents defines two variance strata. `variance_strata`
#' cannot be used with a random-size method or a method with replacement,
#' or with a certainty plan with zones, whose variance strata are fixed by
#' the plan. [variance_estimation] gives the treatment of the variance strata in
#' each export, units selected with certainty included.
#'
#' @examples
#' ## Simple stratification: 20 EAs per region
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 20) |>
#'   execute(bfa_eas, seed = 1234)
#'
#' ## With an allocation method the same n is a total: 20 EAs in all,
#' ## shared as evenly as possible across the 13 regions
#' shared <- sampling_design() |>
#'   stratify_by(region, alloc = "equal") |>
#'   draw(n = 20) |>
#'   execute(bfa_eas, seed = 1234)
#' table(shared$region)
#'
#' ## Proportional allocation across regions
#' sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 123)
#'
#' ## Neyman allocation using pre-computed variances
#' sampling_design() |>
#'   stratify_by(region, alloc = "neyman", variance = bfa_eas_variance) |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 12)
#'
#' ## Optimal allocation considering both variance and cost
#' sampling_design() |>
#'   stratify_by(region, alloc = "optimal",
#'               variance = bfa_eas_variance,
#'               cost = bfa_eas_cost) |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 1)
#'
#' ## Power allocation (Bankier, 1988)
#' sampling_design() |>
#'   stratify_by(
#'     region,
#'     alloc = "power",
#'     cv = data.frame(
#'       region = levels(bfa_eas$region),
#'       cv = c(0.40, 0.35, 0.12, 0.20, 0.30, 0.18,
#'              0.15, 0.38, 0.22, 0.32, 0.17, 0.45, 0.25)
#'     ),
#'     importance = data.frame(
#'       region = levels(bfa_eas$region),
#'       importance = c(60, 40, 120, 70, 80, 65,
#'                      50, 55, 90, 75, 45, 35, 30)
#'     ),
#'     power = 0.5
#'   ) |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 7)
#'
#' ## EAs allocated in proportion to each region's households rather than to
#' ## its number of EAs
#' households <- stats::aggregate(households ~ region, bfa_eas, sum)
#' names(households)[2] <- "importance"
#' sampling_design() |>
#'   stratify_by(region, alloc = "proportional", importance = households) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 7)
#'
#' ## Custom sample sizes per stratum using a data frame
#' custom_sizes <- data.frame(
#'   region = levels(bfa_eas$region),
#'   n = c(20, 12, 25, 18, 22, 16, 14, 15, 20, 18, 12, 10, 8)
#' )
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = custom_sizes) |>
#'   execute(bfa_eas, seed = 2026)
#'
#' ## Multiple stratification variables
#' sampling_design() |>
#'   stratify_by(region, urban_rural, alloc = "proportional") |>
#'   draw(n = 300, min_n = 2) |>
#'   execute(bfa_eas, seed = 2025)
#'
#' ## One EA per commune, the communes of each province grouped for the
#' ## variance
#' sampling_design() |>
#'   stratify_by(commune, variance_strata = province) |>
#'   draw(n = 1) |>
#'   execute(bfa_eas, seed = 5)
#'
#' @references
#' Bankier, M. D. (1988). Power allocations: determining sample sizes for
#' subnational areas. *The American Statistician*, 42(3), 174-177.
#'
#' Valliant, R., Dever, J. A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*, 2nd ed. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @seealso
#' [sampling_design()] for creating designs,
#' [draw()] for specifying sample sizes,
#' [cluster_by()] for cluster sampling
#'
#' @family design specification
#' @export
stratify_by <- function(
  .data,
  ...,
  alloc = NULL,
  variance = NULL,
  cost = NULL,
  cv = NULL,
  importance = NULL,
  power = NULL,
  variance_strata = NULL
) {
  if (is.data.frame(.data)) {
    abort_frame_misplaced("stratify_by")
  }
  if (!is_sampling_design(.data)) {
    abort_samplyr(
      "{.arg .data} must be a {.cls sampling_design} object",
      class = "samplyr_error_design_expected"
    )
  }
  check_stage_open(.data, "stratify_by")

  vars_quo <- enquos(...)
  if (length(vars_quo) == 0) {
    abort_samplyr(
      "At least one stratification variable must be specified",
      class = "samplyr_error_grouping_variables"
    )
  }

  check_grouping_dots(
    vars_quo,
    "stratify_by",
    stratify_reserved_args,
    "Stratification variables are passed as bare column names."
  )

  vars <- unname(vapply(
    vars_quo,
    function(q) {
      column_term_name(quo_get_expr(q), quo_get_env(q)) %||% NA_character_
    },
    character(1)
  ))
  is_bare_name <- !is.na(vars)
  if (any(!is_bare_name)) {
    abort_samplyr(
      c(
        "{.fn stratify_by} variables must be column names: bare, or
         {.code .data[[v]]} for a name stored in a variable.",
        "x" = "Tidy-select helpers and expressions are not supported.",
        "i" = "Example: {.code stratify_by(region, strata)}",
        "i" = "For names stored in a character vector {.code v}, write
               {.code stratify_by(!!!rlang::syms(v))}."
      ),
      class = "samplyr_error_grouping_variables"
    )
  }

  variance_strata <- parse_variance_strata(enquo(variance_strata), vars)

  alloc <- check_alloc_method(alloc)

  check_alloc_inputs_used(
    alloc,
    list(
      variance = variance,
      cost = cost,
      cv = cv,
      importance = importance,
      power = power
    )
  )

  if (!is_null(variance)) {
    variance <- coerce_aux_input(variance, vars, "var", "variance")
  }
  if (!is_null(cost)) {
    cost <- coerce_aux_input(cost, vars, "cost", "cost")
  }
  if (!is_null(cv)) {
    cv <- coerce_aux_input(cv, vars, "cv", "cv")
  }
  if (!is_null(importance)) {
    importance <- coerce_aux_input(importance, vars, "importance", "importance")
  }
  if (identical(alloc, "power") && is_null(power)) {
    power <- 0.5
  }

  validate_stratify_args(
    alloc = alloc,
    variance = variance,
    cost = cost,
    cv = cv,
    importance = importance,
    power = power,
    vars = vars
  )

  if (!is_null(variance)) {
    variance <- variance[, c(vars, "var"), drop = FALSE]
  }
  if (!is_null(cost)) {
    cost <- cost[, c(vars, "cost"), drop = FALSE]
  }
  if (!is_null(cv)) {
    cv <- cv[, c(vars, "cv"), drop = FALSE]
  }
  if (!is_null(importance)) {
    importance <- importance[, c(vars, "importance"), drop = FALSE]
  }

  strata_spec <- new_stratum_spec(
    vars = vars,
    alloc = alloc,
    variance = variance,
    cost = cost,
    cv = cv,
    importance = importance,
    power = power,
    variance_strata = variance_strata
  )

  current <- .data$current_stage
  if (current < 1 || current > length(.data$stages)) {
    abort_internal(
      "Invalid design state: no current stage",
      call = current_env()
    )
  }

  if (!is_null(.data$stages[[current]]$strata)) {
    abort_samplyr(
      c(
        "Stratification is already defined for this stage.",
        "i" = "To use other stratification variables, change the existing
                 {.fn stratify_by} call. To start the next stage, end this one
                 with {.fn draw}, then call {.fn add_stage}."
      ),
      class = "samplyr_error_stage_duplicate"
    )
  }

  .data$stages[[current]]$strata <- strata_spec
  .data$validated <- FALSE
  .data
}

#' Catch a misplaced or misspelled argument before it is read as a variable
#'
#' The reserved arguments of `stratify_by()` and `cluster_by()` come after
#' `...`, so a near miss such as `allocc` or `Nest`, or an argument of
#' another verb such as `min_n`, is captured as a grouping variable and then
#' reported as a bad variable expression. The error identifies the argument
#' instead. Every name is rejected, because a name on a column would
#' otherwise be dropped, as in `cluster_by(ea, mos = size)`, which would
#' cluster on `ea` and `size`.
#' @noRd
check_grouping_dots <- function(
  vars_quo,
  fn,
  reserved,
  hint,
  call = rlang::caller_env()
) {
  nms <- names(vars_quo) %||% rep("", length(vars_quo))

  for (i in seq_along(vars_quo)) {
    name <- nms[[i]]
    if (!nzchar(name)) {
      next
    }
    near <- suggest_reserved_arg(name, reserved)
    bullets <- stray_arg_bullets(name, reserved)
    # An exact argument of another verb beats a near miss here.
    owner <- design_verb_owning(name, fn)
    expanded <- suggest_reserved_arg(name, reserved, prefix = TRUE)
    if (!is.null(owner)) {
      bullets[["i"]] <- cli::format_inline(
        "{.arg {name}} is an argument of {.fn {owner}}."
      )
    } else if (is.null(near) && !is.null(expanded)) {
      bullets[["i"]] <- cli::format_inline("Did you mean {.arg {expanded}}?")
    }
    abort_samplyr(
      c("{.fn {fn}} received an unexpected argument.", bullets, "i" = hint),
      class = "samplyr_error_unknown_argument",
      call = call
    )
  }

  invisible(vars_quo)
}

#' The other design verb a named argument belongs to, if any
#' @noRd
design_verb_owning <- function(name, fn) {
  verbs <- setdiff(c("draw", "stratify_by", "cluster_by", "add_stage"), fn)
  for (verb in verbs) {
    if (name %in% setdiff(names(formals(verb)), c(".data", "..."))) {
      return(verb)
    }
  }
  NULL
}

#' The named arguments of `stratify_by()` after its dots
#' @noRd
stratify_reserved_args <- c(
  "alloc",
  "variance",
  "cost",
  "cv",
  "importance",
  "power",
  "variance_strata"
)

#' Read the columns of `variance_strata`
#'
#' Variance strata group whole design strata for the variance alone, so
#' columns naming every stratification variable group nothing.
#' @noRd
parse_variance_strata <- function(quo, vars, call = caller_env()) {
  cols <- parse_draw_variables(
    quo,
    "variance_strata",
    class = "samplyr_error_variance_strata_argument",
    call = call
  )
  check_variance_strata_spec(cols, vars, call = call)
}

#' The checks of declared variance strata every entry point runs
#'
#' The builder runs them on the arguments, and the design-file reader on
#' the decoded stage, since a file does not pass through the builders.
#' @noRd
check_variance_strata_spec <- function(cols, vars, call = caller_env()) {
  if (is_null(cols)) {
    return(NULL)
  }
  # One of several stratification variables collapses the strata of its values.
  if (all(vars %in% cols)) {
    abort_samplyr(
      c(
        "{.arg variance_strata} must group the strata, not repeat them.",
        "x" = "Its columns include every stratification variable,
               {.field {vars}}, so each variance stratum would be one design
               stratum.",
        "i" = "Name a frame column that is constant within each design
               stratum and has one value for the strata collapsed together."
      ),
      class = "samplyr_error_variance_strata_argument",
      call = call
    )
  }
  cols
}

#' Reject variance strata with a certainty plan with zones
#'
#' The zones of such a plan are already grouped into variance strata.
#' @noRd
check_variance_strata_plan <- function(strata, plan, call = caller_env()) {
  if (is_null(strata$variance_strata) || is_null(plan$n_psu_per_zone)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg variance_strata} cannot be used with a certainty plan with
       zones.",
      "x" = "The zones of the plan are already grouped into variance
             strata.",
      "i" = "Remove {.arg variance_strata} from {.fn stratify_by}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' The auxiliary inputs each allocation reads
#' @noRd
alloc_inputs <- list(
  equal = character(0),
  proportional = "importance",
  neyman = "variance",
  optimal = c("variance", "cost"),
  power = c("cv", "importance", "power")
)

#' Stop with an error for an allocation input that the allocation does not
#' read
#'
#' An input ignored by the allocation rule, such as `importance` with
#' `alloc = "proportional"`, would otherwise be dropped without a message.
#' `stratify_by()` checks the arguments of the call and the allocator checks
#' the stored spec, which is what a design file restores.
#' @noRd
check_alloc_inputs_used <- function(alloc, inputs, call = caller_env()) {
  supplied <- names(inputs)[!vapply(inputs, is_null, logical(1))]
  used <- if (is_null(alloc)) character(0) else alloc_inputs[[alloc]]
  unused <- setdiff(supplied, used)
  if (length(unused) == 0L) {
    return(invisible(NULL))
  }
  # Name the allocations that read every unused input, else any of them.
  reads_all <- vapply(alloc_inputs, function(x) all(unused %in% x), NA)
  reads_any <- vapply(alloc_inputs, function(x) any(unused %in% x), NA)
  readers <- names(alloc_inputs)[if (any(reads_all)) reads_all else reads_any]
  problem <- if (is_null(alloc)) {
    cli::format_inline(
      "{.arg {unused}} {?is/are} read only by an allocation method, and
       there is no {.arg alloc}."
    )
  } else {
    cli::format_inline(
      "{.val {alloc}} allocation does not use {.arg {unused}}."
    )
  }
  abort_samplyr(
    c(
      "{problem}",
      "i" = cli::format_inline(
        "Remove {.arg {unused}}, or choose an allocation method that uses
         {cli::qty(length(unused))}{?it/them}: {.val {readers}}."
      )
    ),
    class = "samplyr_error_alloc_unused_aux",
    call = call
  )
}

#' The allocation methods that `stratify_by()` accepts
#' @noRd
valid_alloc_methods <- c("equal", "proportional", "neyman", "optimal", "power")

#' Stop with an error for an allocation name `stratify_by()` does not support
#' @noRd
check_alloc_method <- function(alloc, call = caller_env()) {
  if (is_null(alloc)) {
    return(NULL)
  }
  hit <- if (is_character(alloc) && length(alloc) == 1L && !is.na(alloc)) {
    match(alloc, valid_alloc_methods)
  } else {
    NA_integer_
  }
  if (is.na(hit)) {
    given <- if (rlang::is_string(alloc)) {
      cli::format_inline("{.val {alloc}} is not one of them.")
    } else {
      cli::format_inline("It is {.obj_type_friendly {alloc}}.")
    }
    abort_samplyr(
      c(
        "{.arg alloc} must be one of {.val {valid_alloc_methods}}.",
        "x" = "{given}"
      ),
      class = "samplyr_error_alloc_unknown_method",
      call = call
    )
  }
  valid_alloc_methods[[hit]]
}

#' @noRd
validate_stratify_args <- function(
  alloc,
  variance,
  cost,
  cv,
  importance,
  power,
  vars,
  call = rlang::caller_env()
) {
  if (!is_null(alloc)) {
    switch(
      alloc,
      neyman = {
        if (is_null(variance)) {
          abort_samplyr(
            c(
              "{.arg variance} is required for Neyman allocation.",
              "i" = "Supply {.arg variance} as a data frame of the stratification
                     columns and a column named {.field var}, or as a named vector
                     for one stratification variable."
            ),
            call = call,
            class = "samplyr_error_aux_required"
          )
        }
      },
      optimal = {
        if (is_null(variance)) {
          abort_samplyr(
            c(
              "{.arg variance} is required for optimal allocation.",
              "i" = "Supply {.arg variance} as a data frame of the stratification
                     columns and a column named {.field var}, or as a named vector
                     for one stratification variable."
            ),
            call = call,
            class = "samplyr_error_aux_required"
          )
        }
        if (is_null(cost)) {
          abort_samplyr(
            c(
              "{.arg cost} is required for optimal allocation.",
              "i" = "Supply {.arg cost} as a data frame of the stratification
                     columns and a column named {.field cost}, or as a named vector
                     for one stratification variable."
            ),
            call = call,
            class = "samplyr_error_aux_required"
          )
        }
      },
      power = {
        if (is_null(cv)) {
          abort_samplyr(
            c(
              "{.arg cv} is required for power allocation.",
              "i" = "Supply {.arg cv} as a data frame of the stratification
                     columns and a column named {.field cv}, or as a named vector
                     for one stratification variable."
            ),
            call = call,
            class = "samplyr_error_aux_required"
          )
        }
        if (is_null(importance)) {
          abort_samplyr(
            c(
              "{.arg importance} is required for power allocation.",
              "i" = "Supply {.arg importance} as a data frame of the stratification
                     columns and a column named {.field importance}, or as a named vector
                     for one stratification variable."
            ),
            call = call,
            class = "samplyr_error_aux_required"
          )
        }
        if (
          !is.numeric(power) || length(power) != 1 || !is_finite_numeric(power)
        ) {
          abort_samplyr(
            "{.arg power} must be a single finite number in [0, 1]",
            class = "samplyr_error_alloc_power_bounds",
            call = call
          )
        }
        if (power < 0 || power > 1) {
          abort_samplyr(
            "{.arg power} must be between 0 and 1",
            class = "samplyr_error_alloc_power_bounds",
            call = call
          )
        }
      }
    )
  }

  if (!is_null(variance)) {
    validate_aux_df(variance, vars, "var", "variance", call = call)
  }

  if (!is_null(cost)) {
    validate_aux_df(cost, vars, "cost", "cost", call = call)
  }
  if (!is_null(cv)) {
    validate_aux_df(cv, vars, "cv", "cv", call = call)
  }
  if (!is_null(importance)) {
    validate_aux_df(importance, vars, "importance", "importance", call = call)
  }
  invisible(NULL)
}

#' @noRd
validate_aux_df <- function(
  df,
  vars,
  value_col,
  arg_name,
  call = rlang::caller_env()
) {
  # Callers validate auxiliary input types before this helper.
  missing_vars <- setdiff(vars, names(df))
  if (length(missing_vars) > 0) {
    abort_samplyr(
      c(
        "{.arg {arg_name}} must contain every stratification variable.",
        "x" = "Missing column{?s}: {.val {missing_vars}}."
      ),
      class = "samplyr_error_aux_missing_columns",
      call = call
    )
  }

  if (!value_col %in% names(df)) {
    abort_samplyr(
      "{.arg {arg_name}} must contain a {.val {value_col}} column.",
      class = "samplyr_error_aux_missing_value_column",
      call = call
    )
  }

  key_df <- df[, vars, drop = FALSE]
  if (anyNA(key_df)) {
    missing_key_cols <- vars[vapply(key_df, anyNA, logical(1))]
    abort_samplyr(
      c(
        "The stratification columns of {.arg {arg_name}} must not contain
         missing values.",
        "x" = "Columns with missing values: {.val {missing_key_cols}}."
      ),
      class = "samplyr_error_aux_missing_key_values",
      call = call
    )
  }

  dup_keys <- find_duplicate_key_rows(df, vars)
  if (nrow(dup_keys) > 0) {
    dup_labels <- format_key_labels(dup_keys, vars)
    abort_samplyr(
      c(
        "{.arg {arg_name}} must have one row per stratum.",
        "x" = "Strata with several rows: {format_pool_sample(dup_labels)}."
      ),
      class = "samplyr_error_aux_duplicate_keys",
      call = call
    )
  }

  values <- df[[value_col]]
  if (!is_finite_numeric(values)) {
    abort_samplyr(
      "The {.val {value_col}} column of {.arg {arg_name}} must contain finite
       numbers.",
      class = "samplyr_error_aux_non_finite_values",
      call = call
    )
  }

  switch(
    arg_name,
    variance = {
      if (any(values < 0)) {
        abort_samplyr(
          "The values of {.arg variance} must be nonnegative.",
          class = "samplyr_error_aux_variance_bounds",
          call = call
        )
      }
    },
    cost = {
      if (any(values <= 0)) {
        abort_samplyr(
          "The values of {.arg cost} must be positive.",
          class = "samplyr_error_aux_cost_bounds",
          call = call
        )
      }
    },
    cv = {
      if (any(values <= 0)) {
        abort_samplyr(
          "The values of {.arg cv} must be positive.",
          class = "samplyr_error_aux_cv_bounds",
          call = call
        )
      }
    },
    importance = {
      if (any(values <= 0)) {
        abort_samplyr(
          "The values of {.arg importance} must be positive.",
          class = "samplyr_error_aux_importance_bounds",
          call = call
        )
      }
    }
  )
  invisible(NULL)
}

#' Coerce auxiliary input to a data frame
#'
#' Accepts either a data frame (returned as-is) or a named numeric vector
#' which is converted to a two-column data frame. Named vectors are only
#' supported when there is a single stratification variable.
#' @noRd
coerce_aux_input <- function(
  x,
  vars,
  value_col,
  arg_name,
  call = rlang::caller_env()
) {
  if (is.data.frame(x)) {
    return(x)
  }

  if (is.numeric(x) && !is_null(names(x))) {
    if (length(vars) != 1) {
      abort_samplyr(
        c(
          "{.arg {arg_name}} can be a named vector only with a single
           stratification variable.",
          "i" = "Current stratification variables: {.val {vars}}.",
          "i" = "Use a data frame with columns {.val {c(vars, value_col)}}."
        ),
        call = call,
        class = "samplyr_error_aux_invalid_input_type"
      )
    }
    df <- data.frame(names(x), unname(x), stringsAsFactors = FALSE)
    names(df) <- c(vars, value_col)
    return(df)
  }

  if (is.numeric(x) && is_null(names(x))) {
    abort_samplyr(
      c(
        "{.arg {arg_name}} must be a data frame or a named numeric vector.",
        "i" = "For one stratification variable, use names as stratum levels (for example {.code c(A = 1, B = 2)}).",
        "i" = "For multiple stratification variables, use a data frame."
      ),
      class = "samplyr_error_aux_invalid_input_type",
      call = call
    )
  }

  abort_samplyr(
    c(
      "{.arg {arg_name}} must be a data frame or a named numeric vector.",
      "i" = "Named vectors are only supported with one stratification variable."
    ),
    class = "samplyr_error_aux_invalid_input_type",
    call = call
  )
}

#' Reject variance strata on a stage not drawn with fixed counts
#'
#' The expectation of the collapsed strata estimator is known under fixed
#' counts without replacement drawn independently in each stratum. It is
#' unknown for a random sample size, a draw balanced over all strata at once
#' can make the estimator smaller than the variance, and stages drawn with
#' replacement are not covered.
#' @noRd
check_variance_strata_method <- function(
  strata,
  draw_spec,
  call = caller_env()
) {
  if (is_null(strata$variance_strata) || is_null(draw_spec)) {
    return(invisible(NULL))
  }
  random <- is_random_size_method(draw_spec)
  joint <- identical(draw_spec$method, "cube") ||
    isTRUE(draw_spec$method_supports_strata)
  if (!random && !joint && !is_multi_hit_method(draw_spec)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg variance_strata} requires a stage drawn with fixed counts
       without replacement, independently in each stratum.",
      "x" = if (random) {
        "With {.val {draw_spec$method}}, the sample size is random, and the
         collapsed strata estimator used here assumes fixed counts in each
         stratum."
      } else if (joint) {
        "With {.val {draw_spec$method}}, all strata are drawn at once, so the
         strata of a variance stratum are not drawn independently and the
         estimator can underestimate the variance."
      } else {
        "With {.val {draw_spec$method}}, a unit can be selected more than
         once, and variance strata are not available for such a draw."
      },
      "i" = "Remove {.arg variance_strata}, or draw the stage independently
             in each stratum with a fixed-size method without replacement,
             such as {.code method = \"srswor\"}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}
