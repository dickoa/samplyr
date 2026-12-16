#' Columns generated on an executed sample
#'
#' [execute()] returns a `tbl_sample`: the selected rows of the frame and
#' generated columns that record how each row was selected. `k` is the index
#' of the stage, so a two-stage sample contains `.weight_1` and `.weight_2`.
#' The names below are matched exactly, and the literal names `.weight_k`
#' and `.fpc_k` are not reserved. A column of the frame or a column added
#' later, such as `.weight_adj`, is an ordinary column that can be edited,
#' dropped and kept in a later phase.
#'
#' @details
#' The generated columns are listed below. WR denotes a selection with
#' replacement and PMR a selection with minimum replacement.
#'
#' \describe{
#'   \item{`.sample_id`}{The identifier of each output row, numbered from 1
#'     at execution. Under WR or PMR, the hits of one population unit have
#'     different values. A finalized reserve and an occasion returned from a
#'     master keep the numbers of the sample from which they are built, so
#'     the rows they drop leave gaps and each kept row has the number of the
#'     same unit.}
#'   \item{`.weight`}{The sampling weight: the inverse of the inclusion
#'     probability without replacement, and the inverse of the expected
#'     number of hits per output row under WR or PMR.}
#'   \item{`.weight_1`, `.weight_2`, ...}{The sampling weights by stage,
#'     \eqn{1 / q_i^{(k)}}{1/q_i(k)}, where \eqn{q} is an inclusion
#'     probability without replacement and an expected number of hits under
#'     WR or PMR. In a sample of one phase, their product equals `.weight`.
#'     In a sample of several phases, `.weight` also includes the weights of
#'     the earlier phases.}
#'   \item{`.fpc_1`, `.fpc_2`, ...}{The finite population correction of
#'     each stage. The survey export, [as_svydesign()], combines them into a
#'     formula of several levels, such as `~ .fpc_1 + .fpc_2`. The value
#'     depends on the method:
#'     \itemize{
#'       \item An equal-probability stage without replacement (`srswor`,
#'         `systematic`) records N_h, the population size of the stratum, or
#'         N without strata. The sampling fraction f = n / N is computed from
#'         it with the variance.
#'       \item A PPS stage without replacement (`pps_brewer`, `pps_cps` and
#'         the others) also records N_h. It is converted to
#'         \eqn{\pi_i = 1 / w_i}{pi_i = 1/w_i} at the survey export, because
#'         `survey::svydesign()` requires inclusion probabilities for a stage
#'         with unequal probabilities.
#'       \item At a cluster stage, the value counts the clusters of the
#'         stratum or group, not the ultimate units.
#'       \item A stage drawn with replacement or minimum replacement
#'         (`srswr`, `pps_multinomial`, `pps_chromy`, `pps_systematic_mr`,
#'         `cube_wr`) records `Inf`. Its linearized export uses no finite
#'         population correction and the Hansen-Hurwitz variance, an
#'         approximation for minimum replacement and for `cube_wr`. The
#'         replicate exports offer other estimators, as described in
#'         [variance_estimation].
#'     }}
#'   \item{`.draw_1`, `.draw_2`, ...}{The hit number at each stage, for WR
#'     and PMR methods only. Under WR it identifies an independent draw.
#'     Under PMR it numbers the realized hits, which are not necessarily
#'     independent.}
#'   \item{`.certainty_1`, `.certainty_2`, ...}{Whether the resolved
#'     inclusion probability of the unit is one, so that the unit represents
#'     itself and contributes no variance at that stage. It is `TRUE` both
#'     for a unit selected by a `certainty_size` or `certainty_prop` rule
#'     and for a unit whose probability was capped at one. The column is
#'     present at stages with unequal probabilities and at balanced stages.
#'     At a WR or PMR stage, it is `TRUE` only for a unit selected once by a
#'     `certainty_size` or `certainty_prop` rule, because at such a stage,
#'     one expected hit does not imply selection with certainty.}
#'   \item{`.reserve_1`, `.reserve_2`, ...}{At the stage that sets `reserve`
#'     in [draw()], the place of the unit in the list of its pool: 0 for the
#'     main sample, and 1, 2, ... for the reserve units in release order.
#'     The `.weight_k` of the stage is then the inverse of the probability
#'     of the whole list.}
#'   \item{`.zone_1`}{The zone from which a PSU was selected, when stage 1
#'     uses a certainty plan solved with
#'     `svyplan::n_alloc_joint(n_psu_per_zone = )`. Zones are numbered
#'     within each stratum, one or two PSUs are selected in each, and
#'     certainty PSUs have `NA`. With two PSUs per zone, the survey export
#'     uses stratum by zone as the variance strata.}
#'   \item{`.variance_stratum_1`}{The variance stratum of the zone of the PSU,
#'     when the plan selects one PSU per zone. svyplan forms these strata
#'     before selection, with two or three zones each, numbered across
#'     strata, and certainty PSUs have `NA`. The survey export uses them as
#'     the variance strata.}
#'   \item{`.phase1_row`}{In a sample drawn from the sample of an earlier
#'     phase, the position of the row of the earlier phase from which each
#'     row comes. [as_svydesign()] joins the phases on it. A third phase
#'     numbers the rows of the second in `.phase2_row`. A sample whose later
#'     stage is drawn from a separate register does not contain it.}
#'   \item{`.phase1_draw_1`, `.phase1_draw_2`, ...}{In a sample drawn from
#'     the sample of an earlier phase, the hit number (`.draw_k`) of the row
#'     of the earlier phase, for each of its stages that can select a unit
#'     more than once. To draw within each hit, stratify by it, as described
#'     in [as_svydesign()].}
#'   \item{`.stage`}{The last stage executed, the same on every row. It is 1
#'     after `execute(..., stages = 1)` and 2 once a continuation executes
#'     the second stage. A new phase counts its own stages, so it starts at
#'     1.}
#'   \item{`.replicate`}{The replicate identifier, only when `reps` is
#'     given.}
#'   \item{`.panel`}{The panel assignment, only when `panels` is given, as
#'     described in [panel_assignment].}
#'   \item{`.period`, `.subround`}{The occasion at which a row is observed,
#'     in a window of several occasions returned with
#'     `execute(master, period = , subround = )`.}
#'   \item{`.visit`}{The interview number of the unit within its cohort, in
#'     an occasion returned from a master, from the `visit` of the schedule.
#'     In an occasion of a [rotation_program()], it counts the active
#'     occasions of the panel of the unit in the program, with any schedule
#'     of the selection. Permanent units have `NA`.}
#' }
#'
#' The sample also contains the identifiers of the stages and strata.
#'
#' # How the weights are computed
#'
#' Let \eqn{q_i^{(k)}}{q_i(k)} be the resolved selection quantity at stage
#' \eqn{k}: the first-order inclusion probability \eqn{\pi_i^{(k)}}{pi_i(k)}
#' for a method without replacement, and the expected number of hits
#' \eqn{E(K_i^{(k)})}{E(K_i(k))} for WR and PMR methods. The stage weight is
#' \eqn{w_i^{(k)} = 1 / q_i^{(k)}}{w_i(k) = 1 / q_i(k)}:
#'
#' - Under SRS, \eqn{w_i = N / n}{w = N/n}, the same for all units.
#' - Under stratified SRS, \eqn{w_i = N_h / n_h}{w = N_h/n_h} within stratum
#'   \eqn{h}.
#' - Under PPS without replacement, \eqn{w_i = 1 / \pi_i}{w_i = 1/pi_i}, with
#'   \eqn{\pi_i}{pi_i} computed from the measure of size by
#'   `sondage::inclusion_prob()`.
#' - With replacement or minimum replacement,
#'   \eqn{w_i = 1 / E(K_i)}{w_i = 1/E(K_i)} with
#'   \eqn{E(K_i) = n \cdot p_i}{E(K_i) = n * p_i}. A unit selected
#'   \eqn{K_i}{K_i} times appears \eqn{K_i}{K_i} times, each with the same
#'   weight.
#'
#' For every built-in method except `"pps_sps"` and `"pps_pareto"`, the
#' resolved quantity is the first-order inclusion probability or expected
#' number of hits of the design. For these two methods, and for registered
#' methods declared with `probabilities = "approximate"`, it is a target
#' that the method reaches only approximately, so `.weight` is the inverse
#' of a target probability. This is the usual practice for these methods.
#' The difference is usually small, but it is a bias of the method. The
#' probability tier is recorded by stage in the frame digest, reported by
#' [frame_summary()] in the `probabilities` column, and marked by
#' [summary()][summary.tbl_sample].
#'
#' Across \eqn{K} stages, the weight is the product of the stage weights,
#' each resolved within the clusters selected at the earlier stages:
#' \deqn{w_i = \prod_{k=1}^{K} \frac{1}{q_i^{(k \mid S^{(k-1)})}}}{w_i = prod_k 1 / q_i(k | S(k-1))}
#' For a design without replacement at every stage, this is the inverse of
#' the overall inclusion probability. A WR or PMR stage contributes a factor
#' for each hit. For example, 5 of 30 EAs in a region and then 12 of 50
#' households in each selected EA give
#' \eqn{(30/5) \times (50/12) = 25}{(30/5) * (50/12) = 25}.
#'
#' A new phase executed on the sample of an earlier phase multiplies the
#' phase-1 weight by the conditional phase-2 weight,
#' \eqn{w_i = w_i^{(1)} \times w_i^{(2 \mid 1)}}{w_i = w_i(1) * w_i(2 | 1)},
#' which gives the double-expansion estimator, the \eqn{\pi^*}{pi*} estimator
#' of \enc{Särndal}{Sarndal}, Swensson and Wretman (1992, sec. 9.3).
#'
#' @references
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992). *Model
#' Assisted Survey Sampling*. Springer.
#'
#' @name sample_columns
#' @family reference topics
#' @seealso [execute()], which generates them, [frame_summary()] for the
#'   population structure of the sample, [as_svydesign()] for their use in
#'   the export to \pkg{survey}.
NULL

#' Create a new sampling_design object
#'
#' Low-level constructor for sampling_design objects. Users should use
#' [sampling_design()] instead.
#'
#' @param title Optional title for the design
#' @param stages List of sampling_stage objects
#' @param current_stage Index of the current stage being built
#' @param validated Logical indicating if design has been validated
#'
#' @return A sampling_design object
#' @noRd
new_sampling_design <- function(
  title = NULL,
  stages = list(),
  current_stage = 0L,
  validated = FALSE
) {
  structure(
    list(
      title = title,
      stages = stages,
      current_stage = current_stage,
      validated = validated
    ),
    class = "sampling_design"
  )
}

#' Validate a sampling_design object
#' @noRd
validate_sampling_design <- function(x, call = caller_env()) {
  if (!inherits(x, "sampling_design")) {
    abort_samplyr(
      "Object must be a {.cls sampling_design}",
      call = call,
      class = "samplyr_error_design_expected"
    )
  }

  if (!is_null(x$title) && !is_character(x$title)) {
    abort_samplyr(
      "{.arg title} must be a character string",
      call = call,
      class = "samplyr_error_design_argument"
    )
  }

  if (!is.list(x$stages)) {
    abort_samplyr(
      "{.arg stages} must be a list",
      call = call,
      class = "samplyr_error_design_argument"
    )
  }

  x
}

#' Test if object is a sampling_design
#'
#' @param x Object to test
#' @return Logical
#' @family helpers
#' @examples
#' design <- sampling_design() |> draw(n = 20)
#' is_sampling_design(design)
#' is_sampling_design(bfa_eas)
#' @export
is_sampling_design <- function(x) {
  inherits(x, "sampling_design")
}

#' Create a new sampling_stage object
#'
#' Low-level constructor for sampling_stage objects.
#'
#' @param label Optional label for the stage
#' @param strata Stratification specification
#' @param clusters Cluster specification
#' @param draw_spec Draw specification
#'
#' @return A sampling_stage object
#' @noRd
new_sampling_stage <- function(
  label = NULL,
  strata = NULL,
  clusters = NULL,
  draw_spec = NULL
) {
  structure(
    list(
      label = label,
      strata = strata,
      clusters = clusters,
      draw_spec = draw_spec
    ),
    class = "sampling_stage"
  )
}

#' Create a stratum specification
#'
#' @param vars Character vector of stratification variable names
#' @param alloc Allocation method
#' @param variance Variance data frame for Neyman/optimal allocation
#' @param cost Cost data frame for optimal allocation
#' @param cv Coefficient-of-variation data frame for power allocation
#' @param importance Importance/size data frame for power allocation
#' @param power Power exponent for power allocation
#'
#' @return A stratum_spec object
#' @noRd
new_stratum_spec <- function(
  vars,
  alloc = NULL,
  variance = NULL,
  cost = NULL,
  cv = NULL,
  importance = NULL,
  power = NULL,
  variance_strata = NULL
) {
  structure(
    list(
      vars = vars,
      alloc = alloc,
      variance = variance,
      cost = cost,
      cv = cv,
      importance = importance,
      power = power,
      variance_strata = variance_strata
    ),
    class = "stratum_spec"
  )
}

#' Create a cluster specification
#'
#' @param vars Character vector of clustering variable names
#' @param nest Whether ids are read within the stage's strata
#' @param within Strata variables that frame resolution added to `vars`.
#'   `NULL` until the stage has been resolved against a frame.
#'
#' @return A cluster_spec object
#' @noRd
new_cluster_spec <- function(vars, nest = TRUE, within = NULL) {
  structure(
    list(vars = vars, nest = nest, within = within),
    class = "cluster_spec"
  )
}

#' Create a draw specification
#'
#' @param n Sample size
#' @param frac Sampling fraction
#' @param method Selection method
#' @param mos Measure of size variable name
#' @param prn Permanent random number variable name
#' @param min_n Minimum sample size per stratum
#' @param max_n Maximum sample size per stratum
#' @param round Rounding method
#' @param control List of quosures for control sorting
#' @param certainty_size Absolute MOS threshold for certainty selection
#' @param certainty_prop Proportional MOS threshold for certainty selection
#'
#' @return A draw_spec object
#' @noRd
new_draw_spec <- function(
  n = NULL,
  frac = NULL,
  method = "srswor",
  mos = NULL,
  prn = NULL,
  aux = NULL,
  bounds = NULL,
  spread = NULL,
  min_n = NULL,
  max_n = NULL,
  round = "up",
  control = NULL,
  certainty_size = NULL,
  certainty_prop = NULL,
  certainty_overflow = "error",
  certainty_plan = NULL,
  on_empty = "error",
  on_capped = "warn",
  reserve = NULL,
  method_type = NULL,
  method_fixed = NULL,
  method_variance = NULL,
  method_probabilities = NULL,
  method_implementation = NULL,
  method_supports_strata = NULL
) {
  method <- canonical_method_name(method, method_type)
  # Recover probability tiers from built-ins or registered methods.
  method_probabilities <- method_probabilities %||%
    builtin_method_probabilities(method)
  structure(
    list(
      n = n,
      frac = frac,
      method = method,
      mos = mos,
      prn = prn,
      aux = aux,
      bounds = bounds,
      spread = spread,
      min_n = min_n,
      max_n = max_n,
      round = round,
      control = control,
      certainty_size = certainty_size,
      certainty_prop = certainty_prop,
      certainty_overflow = certainty_overflow,
      certainty_plan = certainty_plan,
      on_empty = on_empty,
      on_capped = on_capped,
      reserve = reserve,
      method_type = method_type,
      method_fixed = method_fixed,
      method_variance = method_variance,
      method_probabilities = method_probabilities,
      method_implementation = method_implementation,
      method_supports_strata = method_supports_strata
    ),
    class = "draw_spec"
  )
}

#' Create a new tbl_sample object
#'
#' Low-level constructor for tbl_sample objects. This is the result
#' of executing a sampling design.
#'
#' @param data The sampled data frame
#' @param design The design that was executed
#' @param stages_executed Integer vector of executed stages
#' @param seed Random seed used
#' @param metadata Additional metadata
#'
#' @return A tbl_sample object
#' @noRd
new_tbl_sample <- function(
  data,
  design,
  stages_executed,
  seed = NULL,
  metadata = list()
) {
  if (!inherits(data, "tbl_df")) {
    data <- tibble::as_tibble(data)
  }
  structure(
    data,
    design = design,
    stages_executed = stages_executed,
    seed = seed,
    metadata = metadata,
    class = unique(c("tbl_sample", class(data)))
  )
}

#' Test if object is a tbl_sample
#'
#' @param x Object to test
#' @return Logical
#' @family helpers
#' @examples
#' sample <- sampling_design() |> draw(n = 20) |> execute(bfa_eas, seed = 1)
#' is_tbl_sample(sample)
#' is_tbl_sample(bfa_eas)
#' @export
is_tbl_sample <- function(x) {
  inherits(x, "tbl_sample")
}

#' Coerce to a tbl_sample
#'
#' Restores the `tbl_sample` class on a data frame that has sampling
#' attributes (`design`, `stages_executed`) but has lost its class, for
#' example after a tidyr operation such as [tidyr::uncount()].
#'
#' @section Class preservation:
#'
#' dplyr verbs that keep the `.weight` column (`mutate()`, `filter()`,
#' `select()`, `arrange()`, the joins) return a `tbl_sample`. Verbs that
#' drop it, such as `summarise()` and `count()`, return a plain tibble.
#'
#' Preserving the class does not mean the sample remains analyzable:
#' operations that remove, add, or duplicate rows, or overwrite
#' internal design columns (`.weight`, `.fpc_k`, ...), mark the sample
#' as modified. Design-based computations ([as_svydesign()],
#' [joint_expectation()], [design_effect()]) reject modified samples.
#' [as_svydesign()] documents what the check covers, and why dropping
#' out-of-domain rows before conversion is not domain estimation.
#' Restoring the
#' class with `as_tbl_sample()` does not clear the mark: the data is
#' re-verified against the integrity record stored at execution, so a
#' stripped, altered, and restored object is detected.
#'
#' Some operations strip the class but keep the sampling attributes.
#' Use `as_tbl_sample()` to restore it:
#' - `tidyr::uncount()`
#' - `tibble::as_tibble()`
#' - `as.data.frame()`
#'
#' For an operational multi-stage listing, keep the unmodified partial sample
#' as the first argument to [execute()] and pass the expanded plain object only
#' as its frame. Restoring the listing itself is not required. A plain object
#' that still has sample provenance is rejected as the frame of a fresh
#' design execution, because that would rerun stage 1.
#'
#' Other operations strip both class and attributes and are
#' not recoverable. Use dplyr alternatives instead:
#' - `base::merge()`: use `dplyr::left_join()` etc.
#' - `base::cbind()`: use `dplyr::bind_cols()`
#' - `tidyr::pivot_longer()` / `tidyr::pivot_wider()`
#'
#' @param x A data frame with sampling attributes.
#' @param ... Must be empty.
#'
#' @return A `tbl_sample`, or an error if `x` does not have the
#'   required attributes.
#'
#' @examples
#' design <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 20)
#'
#' sample <- execute(design, bfa_eas, seed = 42)
#'
#' # as_tibble() strips the class but keeps attributes
#' plain <- tibble::as_tibble(sample)
#' is_tbl_sample(plain)
#'
#' # as_tbl_sample() restores it
#' restored <- as_tbl_sample(plain)
#' is_tbl_sample(restored)
#' @family helpers
#' @export
as_tbl_sample <- function(x, ...) {
  UseMethod("as_tbl_sample")
}

#' @rdname as_tbl_sample
#' @export
as_tbl_sample.tbl_sample <- function(x, ...) {
  rlang::check_dots_empty()
  x
}

#' @rdname as_tbl_sample
#' @export
as_tbl_sample.data.frame <- function(x, ...) {
  rlang::check_dots_empty()
  design <- attr(x, "design")
  stages <- attr(x, "stages_executed")
  if (is.null(design) || is.null(stages)) {
    abort_samplyr(
      c(
        "Cannot coerce to {.cls tbl_sample}.",
        "i" = "The object does not have the required sampling attributes."
      ),
      class = "samplyr_error_tbl_sample_missing_attributes"
    )
  }
  out <- new_tbl_sample(
    data = x,
    design = design,
    stages_executed = stages,
    seed = attr(x, "seed"),
    metadata = attr(x, "metadata")
  )
  # Restoring a class must not hide sample modifications.
  apply_integrity_marks(out)
}

#' Get the design specification stored on a sample
#'
#' Returns the `sampling_design` metadata attached to a `tbl_sample`. This is
#' the original design object used to create the sample, including all stage
#' specifications, labels, stratification, clustering, and draw settings.
#' One difference is possible: at a stage whose cluster ids repeat across its
#' strata, the cluster key also contains the strata it was read within, and
#' prints as `town (within county)`. See [cluster_by()].
#'
#' This is especially useful for:
#' - inspecting the design after execution
#' - programmatic workflows that need to branch on design metadata
#' - continuation workflows, where later calls to [execute()] resume from a
#'   partially executed sample
#'
#' @param x A `tbl_sample` object.
#'
#' @return The `sampling_design` object stored in `x`.
#'
#' @examples
#' design <- sampling_design(title = "Example") |>
#'   stratify_by(region) |>
#'   draw(n = 20)
#'
#' sample <- execute(design, bfa_eas, seed = 1)
#'
#' get_design(sample)
#'
#' # The returned object is the original sampling_design
#' is_sampling_design(get_design(sample))
#' @family helpers
#' @export
get_design <- function(x) {
  if (!is_tbl_sample(x)) {
    abort_samplyr(
      "{.arg x} must be a {.cls tbl_sample}",
      class = "samplyr_error_sample_expected"
    )
  }
  attr(x, "design")
}

#' Get the executed stage numbers stored on a sample
#'
#' Returns the stage indices that have been executed for a `tbl_sample`.
#' For a fully executed single-stage design, this is typically `1L`. For
#' partial execution or continuation workflows, this indicates how far the
#' design has progressed.
#'
#' This is mainly useful for:
#' - checking whether a multi-stage design was executed completely
#' - writing continuation workflows that resume from the next stage
#' - inspecting samples created with `stages =` in [execute()]
#'
#' @param x A `tbl_sample` object.
#'
#' @return An integer vector of executed stage numbers.
#'
#' @examples
#' design <- sampling_design() |>
#'   add_stage("EAs") |>
#'     cluster_by(ea_id) |>
#'     draw(n = 10, method = "pps_brewer", mos = households) |>
#'   add_stage("Households") |>
#'     draw(n = 5)
#'
#' stage1 <- execute(design, bfa_eas, stages = 1, seed = 1)
#' get_stages_executed(stage1)
#'
#' # A household listing of the selected EAs
#' eas <- unique(as.data.frame(stage1)[c("ea_id", "households")])
#' listing <- data.frame(ea_id = rep(eas$ea_id, eas$households))
#' full_sample <- execute(stage1, listing, seed = 2)
#' get_stages_executed(full_sample)
#' @family helpers
#' @export
get_stages_executed <- function(x) {
  if (!is_tbl_sample(x)) {
    abort_samplyr(
      "{.arg x} must be a {.cls tbl_sample}",
      class = "samplyr_error_sample_expected"
    )
  }
  attr(x, "stages_executed")
}

#' Reconstruct a tbl_sample after dplyr operations
#'
#' This method ensures that the tbl_sample class is only preserved
#' when the essential column (.weight) is still present.
#' Operations like `summarise()` or `count()` that remove this column
#' will return a regular tibble instead.
#'
#' Operations that change the number of rows (filtering, joins that
#' drop or duplicate rows) keep the class but mark the sample as
#' modified: the stored design then no longer describes the data, so
#' design-based computations ([as_svydesign()], [joint_expectation()],
#' [design_effect()]) stop with an error on the sample and point to
#' survey-side domain analysis instead. Dropping an internal design column
#' (for example `select()` without `.fpc_1`) is marked the same way,
#' because the export would silently change (a missing FPC column
#' falls back to no finite population correction). Reordering rows,
#' reordering columns, and adding ordinary data columns are harmless
#' and are not marked.
#'
#' @param data The modified data
#' @param template The original tbl_sample object
#' @return A tbl_sample if essential columns present, otherwise a tibble
#' @export
#' @keywords internal
dplyr_reconstruct.tbl_sample <- function(data, template) {
  if (inherits(template, "grouped_df")) {
    # Reattach provenance after grouped reconstruction.
    out <- NextMethod()
    if (!".weight" %in% names(out)) {
      return(out)
    }
    return(restore_tbl_sample(out, template))
  }
  restore_tbl_sample(data, template)
}

#' Attach sample provenance to a grouped data frame
#'
#' `tbl_sample` is placed ahead of `grouped_df` so samplyr's methods
#' (ungroup, the dplyr hooks, `[`) dispatch first. Grouped verbs still
#' reach the `grouped_df` methods through NextMethod().
#' @noRd
as_grouped_sample <- function(out, template) {
  attr(out, "design") <- attr(template, "design")
  attr(out, "stages_executed") <- attr(template, "stages_executed")
  attr(out, "seed") <- attr(template, "seed")
  attr(out, "metadata") <- attr(template, "metadata")
  cls <- class(out)
  if (!"tbl_sample" %in% cls) {
    class(out) <- c("tbl_sample", cls)
  }
  out
}

#' Group a tbl_sample without losing sample provenance
#'
#' Grouping does not change rows or design columns, so a grouped
#' sample keeps its clean/modified state. `group_by()` and `ungroup()`
#' do not use the dplyr extension generics, so explicit methods are
#' required (see the dplyr extending documentation).
#'
#' @param .data A `tbl_sample` object.
#' @param ... Grouping variables, passed to [dplyr::group_by()]
#' @param .add,.drop Passed to [dplyr::group_by()]
#' @return A grouped tbl_sample
#' @examples
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 20) |>
#'   execute(bfa_eas, seed = 1)
#'
#' # Grouping keeps the sample class and its provenance
#' grouped <- dplyr::group_by(sample, region)
#' is_tbl_sample(grouped)
#' dplyr::summarise(grouped, n = dplyr::n())
#' @export
#' @keywords internal
group_by.tbl_sample <- function(
  .data,
  ...,
  .add = FALSE,
  .drop = dplyr::group_by_drop_default(.data)
) {
  out <- NextMethod()
  if (dplyr::is_grouped_df(out)) {
    as_grouped_sample(out, .data)
  } else {
    # group_by() with no variables returns an ungrouped frame
    restore_tbl_sample(out, .data)
  }
}

#' @rdname group_by.tbl_sample
#' @param x A grouped `tbl_sample` object.
#' @export
#' @keywords internal
ungroup.tbl_sample <- function(x, ...) {
  out <- NextMethod()
  if (dplyr::is_grouped_df(out)) {
    # Partial ungrouping (ungroup(x, some_var)) keeps a grouped frame
    as_grouped_sample(out, x)
  } else {
    restore_tbl_sample(out, x)
  }
}

#' Centralized tbl_sample restoration
#'
#' Every method that rebuilds a tbl_sample from new data and a template
#' (dplyr_reconstruct, `[`, vec_restore, grouping) funnels through this
#' helper, so validity has a single definition:
#'
#' - `.weight` gone: not a sample anymore, demote to a plain tibble
#'   with the sampling attributes stripped.
#' - Row count changed: mark "rows".
#' - Internal design column missing: mark "columns".
#'
#' Marks give immediate feedback. The integrity record in
#' metadata$integrity remains the authoritative check at the analysis
#' boundary (sample_realization_status()).
#' @noRd
restore_tbl_sample <- function(data, template) {
  if (!".weight" %in% names(data)) {
    return(demote_to_tibble(data))
  }
  if (inherits(data, "grouped_df")) {
    # Keep grouping below sample provenance in the class vector.
    out <- as_grouped_sample(data, template)
  } else {
    out <- new_tbl_sample(
      data = data,
      design = attr(template, "design"),
      stages_executed = attr(template, "stages_executed"),
      seed = attr(template, "seed"),
      metadata = attr(template, "metadata")
    )
  }
  if (nrow(data) != nrow(template)) {
    out <- mark_sample_modified(out, "rows")
  }
  internal_cols <- samplyr_internal_cols(template)
  if (!all(internal_cols %in% names(data))) {
    out <- mark_sample_modified(out, "columns")
  }
  out
}

#' @noRd
demote_to_tibble <- function(data) {
  data <- tibble::as_tibble(data)
  class(data) <- setdiff(class(data), "tbl_sample")
  attr(data, "design") <- NULL
  attr(data, "stages_executed") <- NULL
  attr(data, "seed") <- NULL
  attr(data, "metadata") <- NULL
  data
}

#' Restore a tbl_sample after vctrs operations
#'
#' vctrs restores attributes from a prototype after operations like
#' [vctrs::vec_rbind()]. The default restoration copies them blindly,
#' which would give `vec_rbind(sample, sample)` a "clean" doubled
#' realization. Routing through the shared restore
#' helper applies the same demotion and marking rules as the dplyr
#' hooks. (The integrity record catches base `rbind()` and any other
#' route at the analysis boundary regardless.)
#'
#' @param x The data to restore
#' @param to The tbl_sample prototype
#' @param ... Unused
#' @return A tbl_sample or plain tibble, per the restoration rules
#' @export
#' @keywords internal
vec_restore.tbl_sample <- function(x, to, ...) {
  restore_tbl_sample(x, to)
}

#' Track row-set changes from dplyr verbs
#'
#' filter(), slice(), arrange(), and friends funnel through
#' dplyr_row_slice(). Row removal or duplication is recorded on the
#' result (see [dplyr_reconstruct.tbl_sample()]). A pure reordering is
#' not. The location check catches same-length changes (for example
#' `slice(c(1, 1, 3:n))`) that a row-count comparison would miss.
#'
#' @param data A `tbl_sample` object.
#' @param i Row locations, as passed by dplyr
#' @param ... Additional arguments passed to the default method
#' @return A tbl_sample, marked as modified if the row set changed
#' @export
#' @keywords internal
dplyr_row_slice.tbl_sample <- function(data, i, ...) {
  out <- NextMethod()
  # Grouped row slices need explicit provenance restoration.
  if (
    is.data.frame(out) &&
      !is_tbl_sample(out) &&
      ".weight" %in% names(out)
  ) {
    out <- restore_tbl_sample(out, data)
  }
  if (is_tbl_sample(out)) {
    loc <- vctrs::vec_as_location(i, n = nrow(data))
    if (length(loc) != nrow(data) || anyDuplicated(loc) > 0L) {
      out <- mark_sample_modified(out, "rows")
    }
  }
  out
}

#' Extract one replicate of a stack with `filter()`
#'
#' When only one replicate of a stack has rows after random-size draws, a filter
#' to it keeps every row, so the choice is not visible in the row set. A filter
#' whose conditions name `.replicate` and whose result contains one replicate is
#' then marked as an extraction of it, and checked against the integrity record
#' as any other replicate. Other filters, reorderings and base subsetting keep
#' the stack. `.by` and `.preserve` are not conditions: grouping by `.replicate`
#' selects nothing.
#'
#' @exportS3Method dplyr::filter
#' @noRd
filter.tbl_sample <- function(.data, ...) {
  # `.by` and `.preserve` stay in `...`, so the default method still reads
  # them as the caller wrote them.
  conditions <- rlang::enquos(...)
  conditions <- conditions[!names(conditions) %in% c(".by", ".preserve")]
  out <- NextMethod()
  names_replicate <- any(vapply(
    conditions,
    function(q) ".replicate" %in% all.vars(rlang::quo_get_expr(q)),
    logical(1)
  ))
  if (names_replicate && takes_one_replicate(out, .data)) {
    out <- mark_sample_modified(out, "rows")
  }
  out
}

#' Whether a filter result contains one replicate of a stack with several
#' @noRd
takes_one_replicate <- function(out, data) {
  is_tbl_sample(out) &&
    ".replicate" %in% names(out) &&
    nrow(out) > 0L &&
    !anyNA(out$.replicate) &&
    length(unique(out$.replicate)) == 1L &&
    recorded_replicates(data) > 1L
}

#' Track renames of internal design columns
#'
#' [dplyr::rename()] assigns names directly instead of reconstructing,
#' so renamed internal columns are caught here. Renaming `.weight_1`
#' away breaks the export exactly like dropping it.
#'
#' @param x A `tbl_sample` object.
#' @param value New column names
#' @return A tbl_sample, marked as modified if an internal design
#'   column was renamed, or a plain tibble if `.weight` was renamed
#' @export
#' @keywords internal
`names<-.tbl_sample` <- function(x, value) {
  internal_cols <- samplyr_internal_cols(x)
  out <- NextMethod()
  if (is_tbl_sample(out) && !".weight" %in% names(out)) {
    return(demote_to_tibble(out))
  }
  if (is_tbl_sample(out) && !all(internal_cols %in% names(out))) {
    out <- mark_sample_modified(out, "columns")
  }
  out
}

#' Track overwrites of internal design columns
#'
#' mutate() and friends funnel through dplyr_col_modify(). Overwriting
#' or dropping an internal design column (`.weight`, `.weight_k`,
#' `.fpc_k`, `.draw_k`, `.certainty_k`, `.zone_k`, `.variance_stratum_k`,
#' `.reserve_k`, `.replicate`, `.sample_id`, `.panel`) breaks the link
#' between the data and the stored design, so the result is marked as
#' modified. Adding or changing ordinary data columns is unaffected.
#'
#' @param data A `tbl_sample` object.
#' @param cols Named list of modified columns, as passed by dplyr
#' @return A tbl_sample, marked as modified if a design column changed
#' @export
#' @keywords internal
dplyr_col_modify.tbl_sample <- function(data, cols) {
  out <- NextMethod()
  # Grouped column modifications need provenance restoration.
  if (
    is.data.frame(out) &&
      !is_tbl_sample(out) &&
      ".weight" %in% names(out)
  ) {
    out <- restore_tbl_sample(out, data)
  }
  if (is_tbl_sample(out)) {
    touched <- intersect(names(cols), names(data))
    if (any(is_samplyr_column(touched))) {
      out <- mark_sample_modified(out, "columns")
    }
  }
  out
}

#' Subset a tbl_sample preserving class
#'
#' Subsetting a tbl_sample with `[` preserves the tbl_sample class
#' and its sampling metadata when the essential column (.weight)
#' remains. Row subsetting that changes the number of rows, and column
#' subsetting that drops internal design columns (`.fpc_k`,
#' `.weight_k`, ...), mark the sample as modified, consistent with
#' [dplyr::filter()] and [dplyr::select()] (see
#' [dplyr_reconstruct.tbl_sample()]).
#'
#' @param x A `tbl_sample` object.
#' @param i Row index
#' @param j Column index
#' @param ... Additional arguments passed to the default method
#' @param drop Coerce to lowest possible dimension
#' @return A tbl_sample if essential columns remain, otherwise a data.frame
#' @method [ tbl_sample
#' @export
`[.tbl_sample` <- function(x, i, j, ..., drop = FALSE) {
  # Capture whether `[` subsets rows before `NextMethod()`.
  matrix_style <- (nargs() - !missing(drop)) >= 3L
  result <- NextMethod()
  if (!is.data.frame(result)) {
    return(result)
  }
  out <- restore_tbl_sample(result, x)
  if (
    is_tbl_sample(out) &&
      matrix_style &&
      !missing(i) &&
      nrow(result) == nrow(x)
  ) {
    # Detect same-length row duplication from the locations.
    loc <- tryCatch(
      vctrs::vec_as_location(i, n = nrow(x)),
      error = function(cnd) NULL
    )
    if (
      !is_null(loc) &&
        (length(loc) != nrow(x) || anyNA(loc) || anyDuplicated(loc) > 0L)
    ) {
      out <- mark_sample_modified(out, "rows")
    }
  }
  out
}
