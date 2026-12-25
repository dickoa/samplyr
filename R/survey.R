#' Convert a tbl_sample to a survey design object
#'
#' `as_svydesign()` converts a sample from [execute()] to a survey design
#' object. Use it with functions such as [survey::svymean()] to estimate means
#' and their standard errors under the sampling design. The strata, clusters,
#' weights and finite population corrections are taken from the design
#' recorded in the sample.
#'
#' @param x A `tbl_sample` returned by [execute()], with at least one row. A
#'   random-size draw can return a sample with no rows under `on_empty`.
#' @param ... Other arguments passed to [survey::svydesign()], or to
#'   [survey::twophase()] for a two-phase sample. Name every argument, with a
#'   name that the receiving function accepts. `nest` and `method` are matched
#'   by exact name. The design arguments `ids`, `strata`, `weights`, `probs`,
#'   `fpc` and `data`, and `subset` for a two-phase sample, are computed from
#'   the sample and cannot be given. `calibrate.formula` is not accepted,
#'   because `.weight` contains design weights. Calibrate the exported design
#'   with [survey::calibrate()]. `variables` is a formula, or a list of columns
#'   with one value per exported row, and the names of their values are
#'   ignored. Joint inclusion probabilities are given with `pps` (see "Joint
#'   inclusion probabilities").
#' @param nest If `TRUE` (default), cluster identifiers are relabeled to be
#'   nested within strata. Passed to [survey::svydesign()]. It has no effect on
#'   a two-phase sample, where setting it gives a warning.
#' @param systematic_variance The treatment of the variance at systematic
#'   stages, which is approximated: as simple random sampling for
#'   `systematic`, by Brewer's approximation for `pps_systematic`, and as
#'   sampling with replacement for `pps_systematic_mr`. With `"warn"`
#'   (default), the approximation is applied with a warning listing the
#'   affected stages. With `"approximate"`, it is applied without a warning,
#'   and with `"error"`, `as_svydesign()` stops with an error.
#'
#'   A stage whose variance does not depend on the frame order is exempt, such as a census
#'   or one unit drawn in each pool, and so is a `pps_systematic` first stage
#'   exported with a `pps` object ([variance_estimation]). The choice and the
#'   affected stages are recorded in the `"samplyr_systematic_variance"`
#'   attribute of the result. [as_svrepdesign()] has the same argument.
#' @param method For a two-phase sample, the variance method of
#'   [survey::twophase()]: `"full"`, used when `method` is `NULL`, `"approx"`
#'   or `"simple"`. For an occasion returned by `execute(master, period = )`,
#'   give `method` to export it as two phases instead of by ultimate clusters.
#'   `method` applies only to these two kinds of sample.
#' @param stages Stages to export, or `NULL` (default) for every executed
#'   stage. With a prefix of the executed stages, such as `1` or `1:2`, the
#'   last stage kept is treated as drawn with replacement within its parent
#'   units, without a finite population correction, so the variation of its
#'   unit totals includes the variance of the stages below. `stages = 1` gives
#'   the ultimate-cluster variance. Below a certainty unit of the last kept
#'   stage, the units selected at the next stage are the primary units of the
#'   stratum of that certainty unit, so their selection contributes to the
#'   variance.
#'
#'   A Poisson stage (`bernoulli`, `pps_poisson`) is not supported when it is
#'   kept or when its units are the primary units below a certainty unit,
#'   because the treatment with replacement omits the variance of its sample
#'   size. `as_svrepdesign()` estimates that variance with `type = "rwyb"`,
#'   `"gen_boot"` or `"fay_gen_rep"`. The same holds for a method that survey
#'   cannot represent, such as a spatial method, at the last kept stage or
#'   below a certainty unit.
#'
#'   For an occasion returned by `execute(master, period = )` or a finalized
#'   reserve, only `stages = 1` is accepted, which is their export in any
#'   case. `stages` cannot be combined
#'   with `pps`, and does not apply to a two-phase sample or a sample with
#'   shared weights.
#' @param empty_units The selected units without units to sample below them
#'   that have a zero row in the export. With `"primary"` (default), only the
#'   empty units of a primary unit without rows have one, and the standard
#'   error of a total is too small when a large share of the primary units is
#'   selected. With `"all"`, every empty unit has one, such as a household
#'   with no eligible member. Estimates then require `na.rm = TRUE`, and
#'   [survey::calibrate()] does not accept the design. `"all"` does not apply
#'   to an occasion exported with `method`, a two-phase sample or a sample
#'   with shared weights ([variance_estimation]).
#'
#' @return A `survey.design2` object. With a `pps` object, and for the exact
#'   variance of a single-stage Poisson sample, the result is a `pps` design,
#'   which inherits from `survey.design`. For a two-phase sample, and for an
#'   occasion exported with `method`, the result is a `twophase` or
#'   `twophase2` object. survey 4.5 or later must be installed.
#'
#' @details
#' # How the design is built
#'
#' One term of `ids` and of `fpc` is built for each executed stage, and one
#' term of `strata` for each stratified stage, so [survey::svydesign()]
#' represents the multi-stage design in its linearization
#' (\enc{Särndal}{Sarndal} et al. 1992, sec. 4.4).
#'
#' - `ids` are the [cluster_by()] variables, combined into one column when a
#'   stage has several. A final stage without clusters has a row identifier,
#'   so its sampling variance is represented. For a stage that can select a
#'   unit more than once, `.draw_k` is used, so each hit is a unit of the
#'   Hansen-Hurwitz variance. This is exact with replacement (WR) and
#'   approximate for minimum replacement (PMR), whose hits are dependent.
#' - `strata` are the stratification variables of each stage, crossed into
#'   one column when a stage has several. Trailing unstratified stages are
#'   omitted, and an unstratified stage before a stratified one has a
#'   constant column.
#' - `weights` is `.weight`, the product of the stage weights
#'   ([sample_columns]). These are design weights, and `.weight` must be the
#'   column returned by [execute()]. Compute nonresponse adjustments and
#'   calibration on the exported design, with [survey::calibrate()] or
#'   [survey::postStratify()].
#' - `fpc` has one scale for every stage. Without an unequal-probability
#'   stage drawn without replacement, an equal-probability stage without
#'   replacement has its stratum population count \eqn{N_h}, and a stage with
#'   replacement has no correction. Otherwise every stage without replacement
#'   has its stage inclusion probability \eqn{\pi_k = 1 / w_k}{pi_k = 1/w_k},
#'   and a stage with replacement has 0. A random-size Poisson stage is
#'   supported only in a single-stage design.
#'
#' An unstratified first stage must have at least two units not selected with
#' certainty, because no variance can be estimated from one unit. This
#' includes a single draw with replacement, because a variance with
#' replacement requires at least two draws. A random-size first stage (`bernoulli`, `pps_poisson`) must
#' select at least two units even when it is stratified, as the Poisson design
#' of survey requires. A census of a single unit, or a single recorded
#' certainty unit, is exported with no first-stage variance. See
#' [variance_estimation] for the variance estimator of each selection method
#' and its exactness.
#'
#' # Joint inclusion probabilities
#'
#' Omit `pps` for the default treatment. Each stage drawn with unequal
#' probabilities without replacement at a fixed size then has Brewer's
#' approximation, a single-stage Poisson sample has its exact variance, and
#' the other stages have the variance of their selection method.
#' `pps = "brewer"` requests the default and requires a fixed-size stage
#' drawn with unequal probabilities without replacement. `pps = FALSE`
#' requires that no stage is drawn in that way, and is accepted for a draw
#' with replacement. `pps` cannot be combined with `stages`, and does not
#' apply to a two-phase sample, because [survey::twophase()] does not use it
#' for the phase-2 variance.
#'
#' The other values are single-stage treatments in survey: `"overton"`,
#' [survey::HR()], [survey::ppsmat()] and [survey::poisson_sampling()]. They
#' describe stage 1 only, so a multi-stage sample is exported at stage 1,
#' with a warning. The exported weights are the final weights of the sample, so
#' totals and means include every stage, and the variance omits the contribution
#' of the later stages. These values require a stage 1 drawn with unequal
#' probabilities, without replacement or by Poisson sampling with a measure of
#' size.
#' `"overton"` and [survey::HR()] require an unstratified first stage of fixed
#' size without certainty units, because survey computes them for one stratum
#' and a certainty unit is placed in a separate stratum.
#' [survey::poisson_sampling()] assumes independent selections and requires a
#' Poisson stage 1.
#'
#' A [survey::ppsmat()] object contains joint inclusion probabilities that you
#' supply, for example from [joint_expectation()]. See [variance_estimation]
#' for the methods for which those values are exact. Build it with
#' `tolerance = 0`. With its default tolerance, `ppsmat()` sets to zero every
#' covariance of two selection indicators below 0.0001 in absolute value
#' after division by their joint probability, and such covariances are
#' common in a large population. The matrix is indexed by row, so the sample
#' must have one row per stage-1 unit, and its diagonal must equal the
#' inclusion probabilities of the rows in their order. This check cannot
#' detect two rows exchanged between units of equal inclusion probability.
#' For a fixed-size
#' stage 1 drawn with unequal probabilities without replacement, a `ppsmat()`
#' object is exported with `variance = "YG"`, the Sen-Yates-Grundy form,
#' unless `variance` is given in `...`, because the Horvitz-Thompson form can
#' be negative even with exact joint probabilities.
#'
#' # Two-phase samples
#'
#' A new design executed with a sample as its frame, as in
#' `phase2 <- execute(design2, phase1)`, is exported with
#' [survey::twophase()]. The phases are joined on `.phase1_row`, the position
#' of the phase-1 row from which each phase-2 row was drawn, so no identifier
#' is required, and a unit selected more than once in phase 1 is linked to the
#' hit reached in phase 2.
#'
#' Rows drawn at a later phase-2 stage from a separate
#' register have no position. For them, the phases are joined on the
#' identifiers declared with [cluster_by()] in either phase, which must
#' identify the phase-1 rows reached in phase 2 and be constant within each
#' phase-2 unit.
#'
#' [survey::twophase()] treats phase 2 as a subset of the phase-1 rows, and
#' the export has the following requirements.
#'
#' - Each phase-2 unit is within one phase-1 primary unit, each hit counting
#'   as one.
#' - Phase 2 is drawn without replacement.
#' - A phase that is not stratified has at least two primary units.
#' - Phase 1 is drawn with equal probabilities or with replacement. `cube` and
#'   the spatial methods are not supported in phase 1.
#' - No stage of either phase uses Poisson sampling (`bernoulli`,
#'   `pps_poisson`).
#' - For `method = "full"`, the units drawn in phase 2 are declared with
#'   [cluster_by()], as in `cluster_by(hh_id)`.
#' - A phase 2 drawn with unequal probabilities requires `method = "full"` and
#'   one of the methods listed in [variance_estimation]. Its joint
#'   probabilities are computed on the phase-1 sample.
#'
#' A phase-1 stratum with a single unit not selected with certainty has no
#' variance estimate. Under `"full"`, `as_svydesign()` stops with an error,
#' because `survey.lonely.psu` has no effect on that method. Under `"approx"`
#' and `"simple"`, that option sets the treatment, and `as_svydesign()` gives
#' a warning under its default `"fail"`, with which a request for a standard
#' error fails.
#'
#' These requirements concern the variance only, and leave the recorded
#' sampling weights unchanged when a sample cannot be exported as two phases.
#' See [variance_estimation] for a
#' comparison of the three methods, the forms of the two-phase variance, and
#' the exports that remain for such a sample, such as this ultimate-cluster
#' design:
#'
#' ```r
#' survey::svydesign(ids = ~ea_id, strata = ~region, weights = ~.weight,
#'                   data = as.data.frame(phase2))
#' ```
#'
#' # A subsample within pools is one phase
#'
#' A phase 2 is exported as one phase when it is drawn by `srswor` or
#' `systematic`, without clusters, with one stratum per final-stage pool of
#' phase 1. An example is `stratify_by(ea_id)` when households are drawn
#' within EAs at the final stage of phase 1. A simple random subsample of a
#' simple random sample is a simple random sample, so `as_svydesign()` and
#' [as_svrepdesign()] export the multi-stage design of phase 1 with a smaller
#' final sample size: the strata, clusters and finite population corrections
#' of phase 1, and the weights of phase 2. `method` does not apply. A phase 2
#' stratified differently from the pools, clustered, or drawn with unequal
#' probabilities is exported as two phases.
#'
#' Below a stage that can select a unit more than once, each hit is a pool,
#' identified by its hit number, as in `stratify_by(ea_id, .phase1_draw_1)`.
#' With `stratify_by(ea_id)` alone, the hits of an EA selected twice form one
#' stratum, and the sample is exported as two phases. When phase 2 is
#' `systematic`, `systematic_variance` applies, unless every unit or one unit
#' of each pool is selected.
#'
#' # Domain analysis and modified samples
#'
#' Estimate for a domain on the exported design of the full sample. Rows
#' dropped before conversion give the same point estimate, but a variance
#' estimate that is generally too small, because the domain sample size is
#' random under the design. An example is given below.
#'
#' `as_svydesign()` requires the rows and the design columns returned by
#' [execute()]. It stops with an error when rows were removed, added or
#' duplicated, when a design column (`.weight`, `.weight_k`, `.fpc_k`, the
#' strata, cluster and declared variance strata columns) was overwritten,
#' dropped or renamed, and when a column was added under the name of a
#' generated column, such as `.variance_stratum_k`.
#'
#' The sample is compared with
#' an integrity record stored at execution, so the check also applies after
#' base R assignment, `rbind()` and the verbs of other packages, and an
#' overwrite with identical values is accepted. Reordering rows, one-to-one
#' joins, new data columns and one complete replicate kept with
#' `filter(.replicate == r)` are accepted.
#'
#' A later stage or a second phase drawn from a modified sample cannot be
#' exported, except with random groups of replicates. To subsample the
#' eligible units of phase 1, draw phase 2 from the sample as executed with
#' the eligibility column as a stratum, then subset the exported design.
#'
#' # Ultimate-cluster variance
#'
#' Many survey programs publish sampling errors computed as if the primary
#' units were drawn with replacement within their strata, without a finite
#' population correction. The estimator uses the variation of the
#' primary-unit totals to account for sampling at later stages, and is called
#' the ultimate-cluster variance (Hansen, Hurwitz and Madow 1953, vol. 1;
#' Wolter 2007, sec. 2.4). Use it for a comparison with an earlier round that
#' published this variance.
#'
#' `as_svydesign(sample, stages = 1)` computes it
#' with the strata and units of the first stage, including the zero rows of
#' empty primary units (see [variance_estimation] for a primary unit selected
#' with probability 1). In a design constructed directly from
#' `as.data.frame(sample)`, the empty units are missing and certainty units
#' are treated as drawn.
#'
#' `stages = 1:k` keeps stages 1 to k - 1 with their corrections and treats
#' stage k in the same way. Use it for a stage whose variance cannot be
#' estimated, such as the selection of one person per household. In the full
#' export, each household is then a stratum of one unit, and
#' `as_svydesign()` gives a warning. Without the correction at stage k, the
#' variance is overstated most where a large share of the units of that stage
#' is selected. survey stops with an error on a stratum with a single unit, as
#' in the full export, unless its treatment is set with
#' `options(survey.lonely.psu = )`.
#'
#' # Other samples
#'
#' An occasion returned by `execute(master, period = )` is exported by
#' ultimate clusters, with the stage-1 units of the master as clusters and its
#' stage-1 strata, or as two phases with `method` ([panel_assignment]). A
#' reserve finalized with `response_status` is exported by ultimate clusters,
#' with rows added for the units found ineligible and for nonrespondents
#' ([reserve_lists]). Finalize a reserve before exporting it. A sample that
#' records units not fielded is exported with a row for each of them
#' ([units_not_fielded]). A sample from
#' [share_weights()] is exported as its links between source and target
#' units, as described there.
#'
#' @references
#' Hansen, M. H., Hurwitz, W. N. and Madow, W. G. (1953). *Sample Survey
#' Methods and Theory*, vol. 1. Wiley.
#'
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992). *Model
#' Assisted Survey Sampling*. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' ## Stratified sample, then a mean and its standard error
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#' svy <- as_svydesign(sample)
#' survey::svymean(~households, svy)
#'
#' # Domain estimate: export the full sample, then subset the design
#' survey::svymean(~households, subset(svy, urban_rural == "Urban"))
#'
#' ## Two stages: EAs by size, then households from a listing
#' selected <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 5, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 8) |>
#'   execute(bfa_eas, stages = 1, seed = 2025)
#' listing <- selected |>
#'   as.data.frame() |>
#'   dplyr::reframe(hh_id = seq_len(households), .by = ea_id)
#' sample <- execute(selected, listing, seed = 2026)
#' svy <- as_svydesign(sample)
#'
#' # The ultimate-cluster variance
#' svy_uc <- as_svydesign(sample, stages = 1)
#'
#' ## A subsample within pools
#' # Half of the households of each EA. The sample is exported as the
#' # two-stage design with 4 households per EA.
#' half <- sampling_design() |>
#'   stratify_by(ea_id) |>
#'   draw(n = 4) |>
#'   execute(sample, seed = 2027)
#' svy_half <- as_svydesign(half)
#'
#' ## Two phases
#' # A simple random sample of 200 EAs, then 100 of them by region.
#' phase1 <- sampling_design() |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 42)
#' phase2 <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   cluster_by(ea_id) |>
#'   draw(n = 100, min_n = 2) |>
#'   execute(phase1, seed = 43)
#' svy_2p <- as_svydesign(phase2)
#' survey::svymean(~households, svy_2p)
#'
#' ## Joint inclusion probabilities for a single-stage Sampford sample
#' # The sample must have one row per stage-1 unit, and "YG" is the
#' # Sen-Yates-Grundy form for fixed-size sampling without replacement.
#' sampford <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 5, method = "pps_sampford", mos = households) |>
#'   execute(bfa_eas, seed = 2025)
#' jip <- joint_expectation(sampford, bfa_eas)
#' svy_joint <- as_svydesign(
#'   sampford,
#'   pps = survey::ppsmat(jip[[1]], tolerance = 0),
#'   variance = "YG"
#' )
#' survey::svytotal(~population, svy_joint)
#'
#' @seealso [execute()] for producing tbl_sample objects,
#'   [survey::svydesign()] for the underlying function,
#'   [as_survey_design.tbl_sample] for converting directly to a srvyr `tbl_svy`,
#'   [as_svrepdesign()] for replicate-weight export,
#'   [as_svydesign.frame_stack()] for overlapping frames
#'
#' @family survey export
#' @export
as_svydesign <- function(x, ...) {
  UseMethod("as_svydesign")
}

#' @rdname as_svydesign
#' @export
as_svydesign.tbl_sample <- function(
  x,
  ...,
  nest = TRUE,
  method = NULL,
  systematic_variance = c("warn", "approximate", "error"),
  stages = NULL,
  empty_units = c("primary", "all")
) {
  systematic_variance <- with_error_class(
    rlang::arg_match(systematic_variance),
    "samplyr_error_survey_argument"
  )
  empty_units <- with_error_class(
    rlang::arg_match(empty_units),
    "samplyr_error_survey_argument"
  )
  every_level <- identical(empty_units, "all")
  check_single_replicate(x, "as_svydesign")
  check_sample_unmodified(x, "as_svydesign", provisional_ok = TRUE)
  check_prn_repeated_parent(x, "as_svydesign")
  check_variance_strata_route(x, "as_svydesign")
  check_dispositions_kept(x, "as_svydesign")
  check_sample_not_empty(x, "as_svydesign")
  check_reserve_settled(x, "as_svydesign")
  rlang::check_installed(
    "survey",
    version = "4.5",
    reason = "to convert a tbl_sample to a survey design object."
  )

  recorded <- holds_unfielded_units(x)
  by_ultimate <- is.numeric(stages) && identical(as.double(stages), 1)
  if (holds_settled_reserve(x) || (recorded && by_ultimate)) {
    check_reserve_export_route(x, "as_svydesign")
    check_stages_ultimate_only(stages, ultimate_route_label(x))
    check_forwarded_args(
      enquos(...),
      owned = svydesign_owned_args,
      accepted = svydesign_accepted_args,
      derived = svydesign_derived_args,
      forwarded_to = "survey::svydesign"
    )
    if (!is_null(method)) {
      abort_method_not_twophase()
    }
    if (!is_null(list(...)[["pps"]])) {
      abort_samplyr(
        c(
          "{.arg pps} cannot be used for {ultimate_route_label(x)}.",
          "i" = "Such a sample is exported by ultimate clusters, with the
                 primary units treated as drawn with replacement, so no
                 inclusion probability enters its variance."
        ),
        class = "samplyr_error_survey_argument"
      )
    }
    systematic_stages <- systematic_approximated_stages(
      get_design(x),
      get_stages_executed(x)[1],
      export_rows(
        x,
        every_level = every_level,
        unfielded = TRUE,
        notify = FALSE
      ),
      sample = x
    )
    check_systematic_variance(
      systematic_stages,
      systematic_variance,
      approximation = "ultimate_cluster"
    )
    return(record_systematic_variance(
      build_reserve_svydesign(
        x,
        nest = nest,
        dots = list(...),
        fn_name = "as_svydesign",
        census_fpc = TRUE,
        every_level = every_level
      ),
      systematic_stages,
      systematic_variance,
      "ultimate_cluster"
    ))
  }

  if (recorded) {
    check_disposition_export_route(x, "as_svydesign")
  }

  # Export shared weights through source-target contributions.
  if (identical(sample_weight_contract(x), "shared")) {
    check_no_export_stages(stages, "a sample with shared weights")
    check_no_empty_units(empty_units, "a sample with shared weights")
    check_forwarded_args(
      enquos(...),
      owned = svydesign_owned_args,
      accepted = svydesign_accepted_args,
      derived = svydesign_derived_args,
      forwarded_to = "survey::svydesign"
    )
    return(svydesign_from_shared_weights(
      x,
      nest = nest,
      method = method,
      systematic_variance = systematic_variance,
      dots = list(...)
    ))
  }

  check_prev_phase_unmodified(x, "as_svydesign")
  composed <- composed_subsample(x)
  if (!is_null(composed)) {
    if (!is_null(method)) {
      abort_samplyr(
        c(
          "{.arg method} applies only to a two-phase sample.",
          "i" = if (
            phase1_is_fixed_one_unit(
              get_prev_phase(x)$sample
            )
          ) {
            "Every unit of phase 1 was selected with certainty, so this second
             phase is exported as a sample of those units, not with {.fn
             survey::twophase}."
          } else {
            "This second phase is drawn within each final-stage pool of phase
             1, so it is exported as the multi-stage design of phase 1 with a
             smaller final sample size, not with {.fn survey::twophase}."
          }
        ),
        class = "samplyr_error_survey_argument"
      )
    }
    x <- composed
  }

  phase_info <- survey_validate_phase_support(
    x,
    allow_twophase = TRUE,
    fn_name = "as_svydesign"
  )
  prev_phase <- phase_info$prev_phase
  is_twophase <- phase_info$is_twophase
  is_activation <- survey_is_activation(phase_info)
  occasion_route <- occasion_export_route(x, phase_info, method)
  if (is_occasion_window(x) && !is_null(method)) {
    abort_samplyr(
      c(
        "{.arg method} applies only to a single occasion.",
        "x" = "This sample contains {sample_occasion_phrase(x)}, and a window
               of occasions is exported by ultimate clusters only."
      ),
      class = "samplyr_error_survey_argument"
    )
  }
  if (
    identical(occasion_route, "twophase") &&
      isTRUE(sample_occasion(x)$provisional)
  ) {
    abort_samplyr(
      c(
        "With {.arg method}, the occasion is exported as two phases, with the
         whole master as the first phase.",
        "x" = "The later stages of this master are drawn one occasion at a
               time, and some are not drawn yet.",
        "i" = "Without {.arg method}, the occasion is exported by ultimate
               clusters from its own rows."
      ),
      class = "samplyr_error_occasion_provisional"
    )
  }
  # An occasion exported as one phase goes to survey::svydesign().
  to_twophase <- is_twophase &&
    !identical(occasion_route, "ultimate_cluster")

  if (to_twophase && !identical(occasion_route, "identity")) {
    check_no_empty_units(
      empty_units,
      if (is_activation) {
        "an occasion exported with {.arg method}"
      } else {
        "a two-phase sample"
      }
    )
  }
  if (identical(occasion_route, "ultimate_cluster")) {
    check_stages_ultimate_only(stages, "an occasion")
  } else if (is_twophase) {
    check_no_export_stages(stages, "a two-phase sample")
  } else {
    stages <- check_export_stages(stages, x)
    if (!is_null(stages) && !is_null(list(...)[["pps"]])) {
      abort_samplyr(
        c(
          "{.arg pps} cannot be combined with {.arg stages}.",
          "i" = "The last kept stage is treated as drawn with replacement, so
                 its inclusion probabilities do not enter the variance."
        ),
        class = "samplyr_error_survey_argument"
      )
    }
  }

  # `subset` belongs only to the two-phase branch.
  check_forwarded_args(
    enquos(...),
    owned = svydesign_owned_args,
    accepted = if (to_twophase) {
      twophase_accepted_args
    } else {
      svydesign_accepted_args
    },
    derived = if (to_twophase) {
      twophase_derived_args
    } else {
      svydesign_derived_args
    },
    forwarded_to = if (to_twophase) "survey::twophase" else "survey::svydesign"
  )

  if (
    identical(occasion_route, "ultimate_cluster") &&
      !is_null(list(...)[["pps"]])
  ) {
    abort_samplyr(
      c(
        "{.arg pps} cannot be used for the export of an occasion by ultimate
         clusters.",
        "i" = "In that export, the primary units of the occasion are treated as
               drawn with replacement, so no inclusion probability enters the
               variance.",
        "i" = "Give {.arg method} for the two-phase export of a master drawn
               with equal probabilities."
      ),
      class = "samplyr_error_survey_argument"
    )
  }

  # `nest` has no effect on a two-phase export.
  if (to_twophase && !missing(nest)) {
    warn_samplyr(
      c(
        "{.arg nest} has no effect on a two-phase sample.",
        "i" = "{.arg nest} is an argument of {.fn survey::svydesign}, and a
               two-phase sample is exported with {.fn survey::twophase}, which
               has no such argument."
      ),
      class = "samplyr_warning_nest_ignored"
    )
  }

  if (is_twophase) {
    method <- if (is_null(method)) {
      NULL
    } else {
      with_error_class(
        rlang::arg_match(method, c("full", "approx", "simple")),
        "samplyr_error_survey_argument"
      )
    }
  } else if (!is_null(method)) {
    abort_method_not_twophase()
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  if (recorded) {
    check_unfielded_pps(list(...)[["pps"]])
    if (is_null(stages)) {
      check_unfielded_poisson(design, stages_executed)
    }
  }

  # Inspect every contributing phase for systematic approximation, on the
  # rows read for the export. The rows of an occasion are read below.
  systematic_stages <- systematic_approximated_stages(
    design,
    stages_executed,
    if (is_null(occasion_route)) {
      export_rows(
        x,
        design,
        stages_executed,
        every_level = every_level,
        unfielded = TRUE,
        notify = FALSE
      )
    } else {
      as.data.frame(x)
    },
    phase = if (is_twophase) 2L else NULL,
    sample = x
  )
  # Single-stage pps specifications drop stages below stage 1, and a matrix or
  # HR object also replaces Brewer's approximation at stage 1.
  user_pps <- list(...)[["pps"]]
  if (
    !is_twophase &&
      is_null(stages) &&
      (identical(user_pps, "overton") ||
        inherits(user_pps, c("pps_spec", "HR")))
  ) {
    systematic_stages <- Filter(
      function(s) {
        identical(s$stage, stages_executed[1]) &&
          !(inherits(user_pps, c("pps_spec", "HR")) &&
            identical(s$method, "pps_systematic"))
      },
      systematic_stages
    )
  }
  if (identical(occasion_route, "ultimate_cluster")) {
    # Only the master's first stage enters the ultimate-cluster variance.
    master_design <- prev_phase$design %||% get_design(prev_phase$sample)
    master_stages <- prev_phase$stages %||%
      get_stages_executed(prev_phase$sample)
    systematic_stages <- systematic_approximated_stages(
      master_design,
      master_stages[1],
      occasion_export_rows(
        x,
        prev_phase$sample,
        master_design,
        master_stages,
        every_level = every_level,
        notify = FALSE
      ),
      sample = prev_phase$sample
    )
  } else if (is_twophase) {
    previous <- prev_phase$sample
    systematic_stages <- c(
      systematic_approximated_stages(
        prev_phase$design %||% get_design(previous),
        prev_phase$stages %||% get_stages_executed(previous),
        export_rows(previous, notify = FALSE),
        phase = 1L,
        sample = previous
      ),
      # An occasion's stages are its master's, and activation is not systematic.
      if (!is_activation) systematic_stages
    )
  }
  if (!is_null(stages) && !is_twophase) {
    systematic_stages <- stage_export_systematic_stages(
      x,
      design,
      stages_executed,
      stages,
      every_level = every_level
    )
  }
  approximation <- if (
    identical(occasion_route, "ultimate_cluster") ||
      identical(stages, 1L)
  ) {
    "ultimate_cluster"
  } else {
    "srswor"
  }
  # A two-phase build rejects entire method families, so the policy is
  # checked after it. No approximation advice follows a rejected export.
  check_systematic <- function() {
    check_systematic_variance(
      systematic_stages,
      systematic_variance,
      approximation = approximation,
      call = rlang::caller_env()
    )
  }
  twophase_build <- is_twophase &&
    !is_activation &&
    !identical(occasion_route, "ultimate_cluster")
  if (!twophase_build) {
    check_systematic()
  }

  record_systematic <- function(result) {
    record_systematic_variance(
      result,
      systematic_stages,
      systematic_variance,
      approximation
    )
  }

  if (identical(occasion_route, "ultimate_cluster")) {
    return(record_systematic(build_activation_ultimate_cluster(
      x,
      prev_phase = prev_phase,
      nest = nest,
      dots = list(...),
      every_level = every_level
    )))
  }

  if (is_activation) {
    return(record_systematic(build_activation_twophase(
      x,
      prev_phase = prev_phase,
      method = method,
      dots = list(...),
      every_level = every_level
    )))
  }

  if (is_twophase) {
    result <- build_twophase_svydesign(
      df = export_rows(x, design, stages_executed),
      design = design,
      stages_executed = stages_executed,
      prev_phase = prev_phase,
      method = method,
      dots = list(...)
    )
    check_systematic()
    record_systematic(result)
  } else {
    result <- build_singlephase_svydesign(
      x,
      dots = list(...),
      nest = nest,
      relax_pps_for_bootstrap = FALSE,
      stages = stages,
      every_level = every_level
    )
    for (held in sample_dispositions(x)) {
      warn_disposition_no_fielded(held)
    }
    record_systematic(result)
  }
}

#' One stage's phase-1 check matrix, by stratum
#'
#' Units of a stratum pair at `-(1 - p) / (n - 1)` under sampling without
#' replacement, and the diagonal is `1 - p`, as survey writes it.
#' @noRd
stratified_dcheck <- function(strata, prob, count, with_replacement) {
  n <- length(strata)
  pairs <- if (with_replacement) {
    list(i = integer(), j = integer())
  } else {
    members <- split(seq_len(n), strata)
    list(
      i = unlist(lapply(members, function(k) rep(k, times = length(k)))),
      j = unlist(lapply(members, function(k) rep(k, each = length(k))))
    )
  }
  off <- pairs$i != pairs$j
  i <- pairs$i[off]
  Matrix::sparseMatrix(
    i = c(i, seq_len(n)),
    j = c(pairs$j[off], seq_len(n)),
    x = c(-(1 - prob[i]) / (count[i] - 1), 1 - prob),
    dims = c(n, n)
  )
}

#' Build a single-phase survey.design from a tbl_sample.
#'
#' Shared by [as_svydesign.tbl_sample()] and generic replicate exports.
#' `relax_pps_for_bootstrap` only permits the existing generic approximation
#' for unsupported balanced or spatial variance families. RWYB bypasses this
#' function and preserves the original stage mechanisms.
#' @noRd
build_singlephase_svydesign <- function(
  x,
  dots,
  nest,
  relax_pps_for_bootstrap = FALSE,
  check_lonely = TRUE,
  omit_uncorrected_fpc = FALSE,
  stages = NULL,
  every_level = FALSE,
  below_certain = FALSE
) {
  rlang::local_error_call(caller_env())
  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  if (every_level) {
    later <- vapply(
      stages_executed[-1L],
      is_poisson_stage,
      logical(1),
      design = design
    )
    check_empty_pools_recorded(x, any(later))
  }
  df <- export_rows(
    x,
    design,
    stages_executed,
    every_level = every_level,
    below_certain = below_certain,
    unfielded = TRUE
  )
  if (!is_null(stages)) {
    return(build_stages_svydesign(
      x,
      df,
      design,
      stages_executed,
      stages,
      dots = dots,
      nest = nest,
      relax_pps_for_bootstrap = relax_pps_for_bootstrap,
      check_lonely = check_lonely,
      every_level = every_level
    ))
  }

  # Only a single-stage specification reaches the resolver.
  user_pps <- survey_user_pps(dots[["pps"]], design, stages_executed, df)
  dots[["pps"]] <- user_pps$pps
  if (
    identical(user_pps$kind, "single_stage") && length(stages_executed) > 1L
  ) {
    warn_samplyr(
      c(
        "{.pkg survey} applies this {.arg pps} specification to one stage.",
        "i" = "Only the stage-1 design is exported, so the variance of the
               later stages is not represented.",
        "i" = "Omit {.arg pps}, or use {.code pps = \"brewer\"}, for the
             multi-stage design with Brewer's approximation at each PPS
             stage."
      ),
      class = "samplyr_warning_pps_single_stage"
    )
    stages_executed <- stages_executed[1]
  }

  spec <- export_stage_spec(df, design, stages_executed)
  id_info <- spec_survey_ids(spec, df)
  df <- id_info$df
  ids_formula <- survey_ids_formula(id_info$id_vars)

  strata <- spec_survey_strata(
    spec,
    df,
    id_stage_indices = id_info$stage_indices
  )
  df <- strata$df

  fpc <- survey_fpc_info(df, design, stages_executed, id_info$stage_indices)
  df <- fpc$df

  if (check_lonely && !every_level) {
    warn_export_empty_parents(x, design, id_info$stage_indices)
    warn_certain_empty_units(x, design, get_stages_executed(x))
  }

  resolved <- survey_resolve_pps(
    df = df,
    design = design,
    stages_executed = stages_executed,
    fpc = fpc,
    user_pps = dots[["pps"]],
    relax_pps_for_bootstrap = relax_pps_for_bootstrap
  )
  df <- resolved$df
  fpc <- resolved$fpc
  pps_arg <- resolved$pps

  if (omit_uncorrected_fpc && first_stage_uncorrected(df, fpc)) {
    fpc$formula <- NULL
  }

  dots[["pps"]] <- NULL
  check_poisson_variance_arg(dots[["variance"]], design, stages_executed[1])
  if (inherits(pps_arg, "ppsmat")) {
    check_collapsed_joint(df, design, stages_executed[1])
    check_joint_matrix(
      pps_arg,
      df,
      stages_executed[1],
      independent = is_poisson_stage(design, stages_executed[1])
    )
    check_joint_singletons(spec, id_info$stage_indices, design)
  } else if (inherits(user_pps$pps, "ppsdcheck")) {
    check_poisson_spec(pps_arg, df, stages_executed[1])
  }
  if (
    inherits(pps_arg, "ppsmat") &&
      identical(
        survey_stage_kind(design$stages[[stages_executed[1]]]$draw_spec),
        "pps_wor"
      ) &&
      !"variance" %in% names(dots)
  ) {
    dots[["variance"]] <- "YG"
  }

  args <- c(
    list(
      ids = ids_formula,
      strata = strata$formula,
      weights = stats::as.formula("~.weight"),
      fpc = fpc$formula,
      data = df,
      nest = nest,
      pps = pps_arg
    ),
    dots
  )
  result <- survey_svydesign(args)
  # A covariance over all units, as for Poisson, reads no stratum's spread.
  if (check_lonely && !inherits(pps_arg, "ppsdcheck")) {
    warn_lonely_strata(
      spec,
      design,
      id_info$stage_indices,
      unread = survey_unread_stages(result, spec$n_rows)
    )
  }
  result
}

#' Convert a tbl_sample to a replicate-weight survey design
#'
#' @description
#' `as_svrepdesign()` converts a sample to a `svyrep.design` object, to use
#' with functions such as [survey::svymean()] and [survey::svytotal()]. The
#' replicate weights are built from the design recorded by [execute()], and
#' `type` sets which stages inform the variance: the first stage only, every
#' stage, or the variance estimator of the sample. [variance_estimators()]
#' reports, before export, which types a sample supports.
#'
#' @inheritParams as_svydesign
#' @param type The replicate method. The types fall in four groups.
#'
#'   The generic types resample the first-stage units within the first-stage
#'   strata, build a [survey::svydesign()] object and convert it with
#'   [survey::as.svrepdesign()]. The stages below the first enter only
#'   through the first-stage totals. Poisson stages require one of the other
#'   groups.
#'   - `"auto"` (default): `"JKn"` for a stratified first stage and `"JK1"`
#'     otherwise. A first stage drawn with unequal probabilities without
#'     replacement, or with certainty units above a later stage, is
#'     stratified in the replicate design, so `"auto"` gives `"JKn"` and
#'     `"JK1"` cannot be used.
#'   - `"JK1"` and `"JKn"`: the delete-one jackknife and its stratified form
#'     (Wolter 2007, ch. 4).
#'   - `"BRR"` and `"Fay"`: balanced half-samples, with Fay's damping set by
#'     `fay.rho` (Wolter 2007, ch. 3). Every first-stage stratum must have an
#'     even number of first-stage units, at least two.
#'   - `"bootstrap"`: the Canty-Davison bootstrap of first-stage units
#'     (Canty and Davison 1999).
#'   - `"subbootstrap"`: the Rao-Wu rescaled bootstrap (Rao, Wu and Yue
#'     1992).
#'
#'   The multistage bootstraps use the sampling fractions or probabilities
#'   of every stage.
#'   - `"mrbbootstrap"`: Preston's multistage rescaled bootstrap (Preston
#'     2009). Each stage must be drawn with equal probabilities or with
#'     replacement, and a certainty unit above a later stage must share its
#'     stratum with another unit.
#'   - `"rwyb"`: the Rao-Wu-Yue-Beaumont bootstrap of every stage (Beaumont
#'     and \enc{Émond}{Emond} 2022), built with the svrep package. It is
#'     never chosen by `"auto"`. The section "Rao-Wu-Yue-Beaumont bootstrap"
#'     gives the supported methods.
#'
#'   The generalized types build factors whose covariance is the variance
#'   estimator of the sample, one term per stage chosen from its selection
#'   method. The section "Generalized replicates" of [variance_estimation]
#'   gives each term.
#'   - `"gen_boot"`: the generalized bootstrap (Bertail and Combris 1997;
#'     Beaumont and Patak 2012). The replicate variance of a total estimates
#'     the estimator, and equals it with `exact_vcov = TRUE` in
#'     `variance_options`.
#'   - `"fay_gen_rep"`: Fay's generalized replication (Fay 1989). It is
#'     deterministic, and the replicate variance of every total equals the
#'     estimator. The number of replicates is the order of a Hadamard matrix
#'     above the rank of the estimator.
#'
#'   With `"random_groups"`, the variance is the spread between the
#'   replicates of `execute(reps = R)`, which are independent samples of the
#'   whole design, so any selection method is supported (Wolter 2007, ch. 2).
#'
#'   The jackknife and balanced types give one set of replicate weights per
#'   sample. The bootstrap types use the session's random stream, so set a
#'   seed before the call, and increase `replicates` until the reported
#'   standard errors are stable. `svrep::estimate_boot_sim_cv()` estimates
#'   that simulation error.
#' @param ... Named arguments. The generic types and `"mrbbootstrap"` pass
#'   them to [survey::as.svrepdesign()] and the replicate-weight function it
#'   calls, such as `replicates`, `fay.rho`, `fpctype` or `mse`. `design`
#'   cannot be given. The other types accept only the arguments listed in
#'   the section "Arguments of the samplyr types".
#' @param stages `NULL` (default) or `1`, accepted by the generic types
#'   only. With `1`, the replicates follow the ultimate-cluster design of
#'   `as_svydesign(x, stages = 1)`: the stage-1 units are resampled within
#'   their strata, as if drawn with replacement, and below a certainty unit
#'   the units of the next stage are resampled, as in that export. A
#'   certainty unit with no stage below it keeps its weight in every
#'   replicate. The first-stage correction is left out, so no warning about
#'   it is raised, and the `systematic_variance` policy still applies.
#' @param systematic_variance The policy for the replicate weights of
#'   `systematic`, `pps_systematic` and `pps_systematic_mr` stages, which no
#'   type except `"random_groups"` reproduces. `"warn"` (default) builds them
#'   with one warning per call, listing every affected stage.
#'   `"approximate"` builds them without a warning, and `"error"` stops with
#'   an error. Census stages and stages with one unit in each pool are
#'   exempt, as in [as_svydesign()].
#'
#' @return A `svyrep.design` object from the survey package. The policy for
#'   systematic stages and the affected stages are recorded in its
#'   `"samplyr_systematic_variance"` attribute. The types `"rwyb"`,
#'   `"gen_boot"`, `"fay_gen_rep"` and `"random_groups"` also record their
#'   method in the `"samplyr_replication"` attribute, with these fields:
#'   - `rank` and `tau`, for the generalized types: the rank of the variance
#'     estimator and the rescaling of the factors. A two-phase `"rwyb"`
#'     records `tau`.
#'   - `exact`, for the generalized types: whether the replicates reproduce
#'     the variance form for every total.
#'   - `target`: the form reproduced, `"design"`, or `"collapsed"` when a
#'     stage is estimated in collapsed variance strata.
#'   - `minimum_replacement` and `single_extra_hit_strata`, for a sample with
#'     a minimum-replacement stage: the form used, and the number of strata
#'     treated as drawn with replacement because one unit has their only
#'     extra hit.
#'   - `phase1_aligned` and `phase1_projected`, for a two-phase sample: see
#'     the section "Matched replicates of two phases".
#'
#' @details
#' # Samples that can be replicated
#'
#' The generic types and `"mrbbootstrap"` convert the design that
#' [as_svydesign()] exports, so the sample must be one that [as_svydesign()]
#' accepts, such as a multi-stage sample, a sample with shared weights or a
#' finalized reserve. Each replicate type has additional requirements, listed
#' under `type`. `"rwyb"`, the
#' generalized types and `"random_groups"` build the replicates from the
#' recorded design, so they also apply to some samples that
#' [as_svydesign()] does not accept, such as a spatially balanced sample
#' under the generalized types. [units_not_fielded] gives the types that
#' apply when a stage records units not fielded. An occasion is replicated
#' by ultimate clusters, except under the generalized types, and the
#' replicates of a window are calibrated on the same totals as its
#' linearized design. Use a type other than `"rwyb"` for an occasion, and
#' other than `"mrbbootstrap"` for an occasion replicated by ultimate
#' clusters.
#'
#' Two-phase samples are replicated in these cases:
#' - A second phase drawn within each final-stage pool of phase 1 is
#'   exported as phase 1's design with a smaller final sample size. It is
#'   replicated by the types that apply to that one-phase design.
#' - A second phase of a phase 1 that consists of one primary unit selected
#'   with certainty at every stage is replicated as a one-phase design of
#'   its second phase.
#' - Under `"rwyb"`, a second phase of one Bernoulli, Poisson or SRSWOR
#'   stage is replicated when phase 1 can be replicated by `"rwyb"`, each
#'   second-phase unit is a first-phase unit, and the part of the variance
#'   left to the second phase is positive semidefinite.
#' - Under `"gen_boot"` and `"fay_gen_rep"`, the second phases described in
#'   the section "Generalized replicates" of [variance_estimation] are
#'   replicated.
#' - Under `"random_groups"`, a two-phase design is replicated when it was
#'   executed in full with `reps`. The first two cases also require
#'   independent executions under this type.
#'
#' # The first stage under the generic types
#'
#' The generic types estimate the variance from the spread of first-stage
#' totals within first-stage strata. That spread includes the variance of
#' the later stages. It needs no finite population correction for a first
#' stage drawn with replacement, and unequal probabilities at later stages
#' enter through the weights. Four cases are approximate, and each raises
#' a warning:
#' - A first stage drawn with unequal probabilities without replacement is
#'   treated as drawn with replacement, and so is an equal-probability first
#'   stage under `"BRR"`, `"Fay"` and `"subbootstrap"`, which apply no
#'   correction. The variance then omits the first-stage correction and
#'   tends to be too large, the more so as the first-stage sampling fraction
#'   grows.
#' - `"JK1"`, `"JKn"` and `"bootstrap"` apply the correction of an
#'   equal-probability first stage to the variance of the later stages too.
#'   The variance is then too small, the more so as the first-stage
#'   sampling fraction grows.
#' - The minimum-replacement methods `pps_chromy` and `pps_systematic_mr`
#'   are treated as drawn with replacement, as in linearization, which
#'   ignores the dependence between hits. `"mrbbootstrap"` uses the same
#'   treatment, with the same warning.
#' - `"bootstrap"` applies one scale to all first-stage strata, so its
#'   variance is too small in the strata with few sampled units and too large
#'   in the others.
#'
#' A first-stage unit selected with certainty above a later stage, by a
#' certainty rule or in a take-all stratum, forms a separate stratum, in
#' which its stage-2 units are resampled. They keep the stage-2 correction
#' where [variance_estimation] gives it as exact, and are treated as drawn
#' with replacement elsewhere, with a warning. The first stage is then
#' stratified, so `"auto"` gives `"JKn"`.
#'
#' # Censuses
#'
#' A take-all stratum of a single stage keeps its full weight in every
#' replicate, so it adds no variance under any type. An unstratified census
#' receives two replicate columns at the full-sample weights under `"JK1"`
#' and `"auto"`, so its variance is zero and it can be shared, stacked and
#' calibrated. When every row has the same weight, the replicate matrix is
#' not compressed, and [survey::calibrate()] then requires
#' `compress = FALSE`. For a stratified census, use `"bootstrap"` or
#' `"rwyb"`, which give a variance of zero, or [as_svydesign()].
#'
#' # Rao-Wu-Yue-Beaumont bootstrap
#'
#' `type = "rwyb"` supports SRS without replacement, independent draws with
#' replacement (`srswr`, `pps_multinomial`), Poisson selection
#' (`bernoulli`, `pps_poisson`), and combinations of these across stages.
#' The fixed-size PPS methods without replacement (`pps_brewer`, `pps_cps`,
#' `pps_sampford`, `pps_systematic`) use approximate joint probabilities,
#' with a warning, and equal-probability systematic stages use the SRS
#' approximation under `systematic_variance`. Balanced, spatial, Pareto,
#' SPS and minimum-replacement methods are not supported, and a custom
#' method must declare a supported variance family.
#'
#' Each stage is resampled with its own units, strata and probabilities. At
#' a stage drawn with replacement, the draws are resampled, not the distinct
#' units, and a unit selected with certainty has a factor of one. Where the
#' variance of a stage is estimated, a stratum with one unit outside
#' certainty is accepted only under Poisson sampling, or at the final stage
#' with `lonely.psu = "certainty"`. A selected unit
#' with no row in the final sample is kept as a row of weight zero, so
#' estimates require `na.rm = TRUE`.
#'
#' # Random groups
#'
#' `type = "random_groups"` treats a sample from `execute(reps = R)` as R
#' independent samples of the same design (Wolter 2007, ch. 2). The
#' estimate is the mean of the R replicate estimates, given by the
#' full-sample weight `.weight / R`. Its variance is the variance of the
#' replicate estimates divided by R, with R - 1 degrees of freedom. This
#' is exact for a total. A mean or a ratio is the ratio of the pooled
#' totals, not the mean of the R replicate ratios, and its variance is
#' approximate. No assumption is made on the selection method, so random
#' groups suit systematic, balanced, spatial and custom stages, at the cost
#' of R samples.
#'
#' A replicate with no selected unit in the population or domain gives
#' a total of zero. Its mean, or any ratio with a zero denominator, is
#' undefined. Under its default settings, the survey package discards
#' undefined replicate estimates with a warning and retains the scale
#' of R replicates. This can underestimate the variance. If every
#' replicate estimate is undefined, variance estimation fails.
#'
#' Every stage and phase must be replicated. When one realized stage or
#' first phase is continued with `reps`, its variance is left out, so
#' replicate that stage or phase too and continue each replicate. A first
#' phase of one primary unit selected with certainty at every stage has no
#' variance, so a later phase replicated over it is accepted. A census of
#' several primary units does not count as fixed. The sample must contain
#' every replicate of its execution.
#'
#' # Arguments of the samplyr types
#'
#' Every argument in `...` must be named, and `type` is matched by exact
#' name.
#' - `"rwyb"` accepts `replicates` (default 500, at least 2), `mse`
#'   (default `TRUE`), `compress` (default `TRUE`) and `lonely.psu`. With
#'   `lonely.psu = "certainty"`, a final-stage stratum with one unit outside
#'   certainty is treated as selected with certainty. The default `"fail"`
#'   stops with an error. With `mse = TRUE` the scale is `1 / replicates`,
#'   and with `mse = FALSE` it is `1 / (replicates - 1)`.
#' - `"gen_boot"` accepts `replicates` (default 500), `mse` (default
#'   `TRUE`), `compress` (default `TRUE`) and `variance_options`.
#' - `"fay_gen_rep"` accepts the same arguments without `replicates`.
#' - `"random_groups"` accepts `mse` (default `FALSE`).
#'
#' A sample with no random selection, such as a census, receives replicate
#' columns at the full-sample weights, as many as `replicates`, or two for
#' a type without `replicates`.
#'
#' # Variance options
#'
#' `variance_options` is a named list accepted by `"gen_boot"` and
#' `"fay_gen_rep"`. Each entry selects a variance form, which the section
#' "Generalized replicates" of [variance_estimation] lists for each selection
#' method.
#' - `psd`: `"no_projection"` keeps the variance form, and a form that is
#'   not positive semidefinite stops the export. For matched two-phase
#'   replicates, a part left to the second phase that is not positive
#'   semidefinite gives unmatched replicates of the original form instead
#'   (see "Matched replicates of two phases"). `"projection"` sets its
#'   negative eigenvalues to zero, which gives the nearest positive
#'   semidefinite form in the Frobenius norm (Higham 1988), with a warning.
#'   Projection changes the estimator and can only increase a variance. The
#'   default is `"no_projection"` for one phase and `"projection"` for two.
#' - `twophase`: the form of a second phase of fixed size, in a two-phase
#'   sample or an occasion. `"syg"` (default) writes the first-phase terms
#'   on pairs of units (Hidiroglou, Rao and Haziza 2009). `"ht"` is the form
#'   of \enc{Särndal}{Sarndal}, Swensson and Wretman (1992, sec. 9.3), which
#'   [survey::twophase()] computes. Both are unbiased, and `"ht"` is more
#'   often indefinite.
#' - `exact_vcov`: `FALSE` (default) or `TRUE`, for `"gen_boot"` only. With
#'   `TRUE`, the replicate covariance equals the estimator, and `replicates`
#'   must exceed its rank.
#' - `tau`: `"auto"` (default) or one positive number, the rescaling of the
#'   factors.
#' - `max_rank`: the largest rank accepted by `exact_vcov` and
#'   `"fay_gen_rep"`, default 2000. A form with stages below the first has
#'   a rank close to its number of final units.
#' - `max_block`: the largest two-phase component computed as a dense
#'   matrix, default 2000.
#' - `systematic`: the form of `systematic` and `pps_systematic` stages, and
#'   of methods registered with `variance_family = "systematic"`.
#'   `"approximate"` (default) keeps the SRS or Brewer approximation.
#'   `"sd1"` and `"sd2"` use successive differences in the order of the
#'   draw (Wolter 2007, ch. 8; Ash 2014), which requires the frame digest.
#'   The `systematic_variance` policy applies to all three.
#' - `balanced`: the form of a `cube` or `cube_wr` stage, and of methods
#'   registered with `variance_family = "balanced"`. `"approximate"`
#'   (default) ignores the balancing. `"deville_tille"` uses the residuals
#'   on the balancing variables (Deville and \enc{Tillé}{Tille} 2005), and
#'   estimates the variance of a total calibrated on the balancing totals.
#'   `"landing"` adds the variance of the landing phase, from
#'   `landing_draws` redraws of the design on `frame`, for a `cube` at the
#'   first stage of a single-phase sample. [variance_estimation] gives the
#'   direction of the error of each form (Breidt and Chauvet 2011).
#' - `frame`: the frame the sample was drawn from. `"landing"` requires it,
#'   and so does `"deville_tille"` for a `cube` drawn on clusters. Its
#'   design columns, row count and row order must match the frame digest of
#'   the execution. A sample executed with `frame_digest = "none"` cannot be
#'   checked, and the export warns.
#' - `landing_draws`: the number of redraws for `"landing"`, default 500.
#'   They use `seed`, or a fixed seed, so the same call gives the same
#'   weights.
#' - `neighbors`: the number of nearest sampled neighbors in the local mean
#'   form of `lpm2` and `scps` stages, default 3. Units tied with the last
#'   neighbor are included.
#' - `pps_brewer`: the form of a `pps_brewer` stratum with exact joint
#'   probabilities, which holds with two draws left after the certainty
#'   units (Brewer 1975) or in a stratum small enough to enumerate.
#'   `"auto"` (default) uses Sen-Yates-Grundy when the record gives every
#'   unit's inclusion probability, and Brewer's approximation otherwise.
#'   `"approximate"` keeps Brewer's approximation. `"syg"` requires
#'   Sen-Yates-Grundy, and so requires the joint probabilities in the
#'   record.
#' - `seed`: one whole number, for `"gen_boot"`. The factors are drawn from
#'   it, the session's random stream is unchanged, and the factors follow
#'   the units, not the row order.
#' - `minimum_replacement`: the estimator of `pps_chromy` and
#'   `pps_systematic_mr` stages, and of methods registered with
#'   `variance_family = "pmr"`. `"approximate"` (default) treats the units
#'   with an extra hit as drawn with replacement. `"brewer"` applies
#'   Brewer's approximation to them. `"syg"` applies Sen-Yates-Grundy with
#'   their exact joint probabilities (Chauvet 2021). It requires the
#'   expected hits of every unit, which `frame_digest = "full"` records at
#'   every stage and `"summary"` at a stage drawn on clusters or with values
#'   equal within each pool. It applies only
#'   to `pps_chromy`, and stops with an error on a stratum with a single extra
#'   hit.
#'
#' # Matched replicates of two phases
#'
#' With a `seed` in `variance_options`, the `"gen_boot"` replicates of a
#' two-phase sample are matched with those of its first phase exported
#' alone with the same `seed`, `replicates` and options. A calibration of
#' the second phase on first-phase estimates can then be computed again in
#' every replicate, for example with `svrep::calibrate_to_sample()` and
#' `control_col_matches = seq_len(replicates)`. Restricting the replicates
#' of the first phase to the second-phase rows instead gives too small a
#' variance for such an estimator, the more so as the first-phase sampling
#' fraction grows (Kim and Yu 2011).
#'
#' The matching applies to a Bernoulli, Poisson or SRSWOR second phase.
#' When the part of the variance left to the second phase is not positive
#' semidefinite, which can happen when the second-phase strata cut across
#' the first-phase strata, it follows `psd`. Under the default
#' `"projection"`, it is projected, with a warning, and the variance of a
#' second-phase total can increase. Under `"no_projection"`, the
#' replicates are not matched and keep the variance of the form. In the
#' `"samplyr_replication"` attribute, `phase1_aligned` reports whether the
#' replicates are matched, and `phase1_projected` whether the second-phase
#' part was projected. [variance_estimation] gives the construction.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' ## A jackknife of a stratified sample
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#'
#' jk <- as_svrepdesign(sample)
#' survey::svytotal(~households, jk)
#' # The linearized standard error, for comparison
#' survey::SE(survey::svytotal(~households, as_svydesign(sample)))
#'
#' ## A generalized bootstrap with a fixed seed
#' # The seed in variance_options leaves the session's random stream
#' # unchanged.
#' boot <- as_svrepdesign(
#'   sample,
#'   type = "gen_boot",
#'   replicates = 500,
#'   variance_options = list(seed = 1)
#' )
#' survey::SE(survey::svytotal(~households, boot))
#'
#' ## The stages that inform the variance
#' # With stages = 1, the jackknife uses the communes only. The generalized
#' # replication uses both stages, and in this example it gives the
#' # linearized standard error.
#' two <- sampling_design() |>
#'   add_stage(label = "Communes") |>
#'   stratify_by(region) |>
#'   cluster_by(commune) |>
#'   draw(n = 2) |>
#'   add_stage(label = "EAs") |>
#'   draw(n = 5) |>
#'   execute(bfa_eas, seed = 1)
#' uc <- as_svrepdesign(two, type = "JKn", stages = 1)
#' fay <- as_svrepdesign(two, type = "fay_gen_rep")
#' survey::SE(survey::svytotal(~households, uc))
#' survey::SE(survey::svytotal(~households, fay))
#' survey::SE(survey::svytotal(~households, as_svydesign(two)))
#'
#' ## Independent replicates of the whole design
#' groups <- sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 42, reps = 5) |>
#'   as_svrepdesign(type = "random_groups")
#' survey::svymean(~households, groups)
#'
#' @references
#' Ash, S. (2014). Using successive difference replication for estimating
#' variances. *Survey Methodology*, 40(1), 47-59.
#'
#' Beaumont, J.-F. and \enc{Émond}{Emond}, N. (2022). A bootstrap variance
#' estimation method for multistage sampling and two-phase sampling when
#' Poisson sampling is used at the second phase. *Stats*, 5(2), 339-357.
#' \doi{10.3390/stats5020019}
#'
#' Beaumont, J.-F. and Patak, Z. (2012). On the generalized bootstrap for
#' sample surveys with special attention to Poisson sampling.
#' *International Statistical Review*, 80(1), 127-148.
#'
#' Bertail, P. and Combris, P. (1997). Bootstrap \enc{généralisé}{generalise}
#' d'un sondage. *Annales \enc{d'Économie}{d'Economie} et de Statistique*, 46,
#' 49-83.
#' \doi{10.2307/20076068}
#'
#' Breidt, F. J. and Chauvet, G. (2011). Improved variance estimation for
#' balanced samples drawn via the cube method. *Journal of Statistical
#' Planning and Inference*, 141(1), 479-487.
#' \doi{10.1016/j.jspi.2010.06.022}
#'
#' Brewer, K. R. W. (1975). A simple procedure for sampling
#' \eqn{\pi}{pi}pswor. *Australian Journal of Statistics*, 17(3), 166-172.
#'
#' Canty, A. J. and Davison, A. C. (1999). Resampling-based variance
#' estimation for labour force surveys. *The Statistician*, 48(3), 379-391.
#'
#' Chauvet, G. (2021). A note on Chromy's sampling procedure. *Journal of
#' Survey Statistics and Methodology*, 9(5), 1050-1061.
#' \doi{10.1093/jssam/smaa025}
#'
#' Deville, J.-C. and \enc{Tillé}{Tille}, Y. (2005). Variance approximation
#' under balanced sampling. *Journal of Statistical Planning and
#' Inference*, 128(2), 569-591.
#'
#' Fay, R. E. (1989). Theory and application of replicate weighting for
#' variance calculations. *Proceedings of the Section on Survey Research
#' Methods*, American Statistical Association, 212-217.
#'
#' Hidiroglou, M. A., Rao, J. N. K. and Haziza, D. (2009). Variance
#' estimation in two-phase sampling. *Australian & New Zealand Journal of
#' Statistics*, 51(2), 127-141. \doi{10.1111/j.1467-842X.2008.00532.x}
#'
#' Higham, N. J. (1988). Computing a nearest symmetric positive
#' semidefinite matrix. *Linear Algebra and its Applications*, 103,
#' 103-118.
#'
#' Kim, J. K. and Yu, C. L. (2011). Replication variance estimation under
#' two-phase sampling. *Survey Methodology*, 37(1), 67-74.
#'
#' Preston, J. (2009). Rescaled bootstrap for stratified multistage
#' sampling. *Survey Methodology*, 35(2), 227-234.
#'
#' Rao, J. N. K., Wu, C. F. J. and Yue, K. (1992). Some recent work on
#' resampling methods for complex surveys. *Survey Methodology*, 18(2),
#' 209-217.
#'
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992).
#' *Model Assisted Survey Sampling*. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @seealso [as_svydesign()] for linearization export,
#'   [survey::as.svrepdesign()] for the underlying conversion
#'
#' @family survey export
#' @export
as_svrepdesign <- function(x, ...) {
  UseMethod("as_svrepdesign")
}

#' @rdname as_svrepdesign
#' @export
as_svrepdesign.tbl_sample <- function(
  x,
  ...,
  type = c(
    "auto",
    "JK1",
    "JKn",
    "BRR",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "Fay",
    "random_groups",
    "gen_boot",
    "fay_gen_rep"
  ),
  systematic_variance = c("warn", "approximate", "error"),
  stages = NULL
) {
  systematic_variance <- with_error_class(
    rlang::arg_match(systematic_variance),
    "samplyr_error_survey_argument"
  )
  type <- with_error_class(
    rlang::arg_match(type),
    "samplyr_error_survey_argument"
  )
  # Random groups are built from the replicates themselves.
  if (!identical(type, "random_groups")) {
    check_single_replicate(x, "as_svrepdesign")
  }
  check_sample_unmodified(x, "as_svrepdesign", provisional_ok = TRUE)
  # Random groups repeat the whole design, PRN draws included.
  if (!identical(type, "random_groups")) {
    check_prn_repeated_parent(x, "as_svrepdesign")
    check_variance_strata_route(x, "as_svrepdesign")
  }
  check_dispositions_kept(x, "as_svrepdesign")
  check_sample_not_empty(x, "as_svrepdesign")
  check_reserve_settled(x, "as_svrepdesign")
  rlang::check_installed(
    "survey",
    version = "4.5",
    reason = "to convert a tbl_sample to a replicate-weight survey design."
  )

  check_forwarded_args(
    enquos(...),
    owned = c("type", "systematic_variance", "stages"),
    accepted = switch(
      type,
      rwyb = c("replicates", "mse", "compress", "lonely.psu"),
      random_groups = "mse",
      gen_boot = c("replicates", "mse", "compress", "variance_options"),
      fay_gen_rep = c("mse", "compress", "variance_options"),
      svrepdesign_accepted_args
    ),
    derived = svrepdesign_derived_args,
    forwarded_to = "survey::as.svrepdesign"
  )
  if (type %in% bootstrap_types && "replicates" %in% names(list(...))) {
    check_replicate_count(list(...)$replicates)
  }
  warn_replicate_argument_ignored(type, list(...))

  if (type %in% genrep_types) {
    return(build_genrep_svrepdesign(
      x,
      type,
      systematic_variance,
      stages = stages,
      ...
    ))
  }

  if (identical(type, "random_groups")) {
    check_no_export_stages(stages, "random-group replicates")
    return(build_random_groups_svrepdesign(x, ...))
  }

  if (holds_settled_reserve(x) || holds_unfielded_units(x)) {
    check_reserve_export_route(x, "as_svrepdesign")
    check_stages_ultimate_only(stages, ultimate_route_label(x))
    if (type %in% c("mrbbootstrap", "rwyb") && holds_unfielded_units(x)) {
      abort_samplyr(
        c(
          "{.fn as_svrepdesign} cannot build {.val {type}} replicates for a
           sample with units recorded as not fielded.",
          "x" = "{.val {type}} replicates every stage, and a unit not fielded
                 has no rows at the stages below it.",
          "i" = "The other types replicate the primary units, which contain the
                 rows of those units."
        ),
        class = "samplyr_error_disposition_export"
      )
    }
    if (type %in% c("mrbbootstrap", "rwyb")) {
      abort_samplyr(
        c(
          "{.fn as_svrepdesign} cannot build {.val {type}} replicates for a
           finalized reserve.",
          "x" = "{.val {type}} uses the probabilities of every stage, and the
                 probability at the finalized stage is unknown, because its
                 respondents are a random subset of a number of respondents
                 that was not observed in the field.",
          "i" = "The other types replicate the primary units, whose totals
                 include the finalized stage."
        ),
        class = "samplyr_error_reserve_full_export"
      )
    }
    systematic_stages <- systematic_approximated_stages(
      get_design(x),
      get_stages_executed(x)[1],
      export_rows(
        x,
        below_certain = TRUE,
        unfielded = TRUE,
        notify = FALSE
      ),
      sample = x
    )
    check_systematic_variance(
      systematic_stages,
      systematic_variance,
      approximation = "generic_replicates",
      fn_name = "as_svrepdesign"
    )
    svy <- build_reserve_svydesign(
      x,
      nest = TRUE,
      dots = list(),
      fn_name = "as_svrepdesign",
      check_lonely = FALSE,
      below_certain = TRUE,
      relax_unsupported = identical(type, "subbootstrap")
    )
    call <- current_env()
    result <- tryCatch(
      if (any(attr(svy, "samplyr_census_rows"))) {
        svrep_census_kept(svy, type, ...)
      } else {
        survey_as_svrepdesign(svy, type = type, ...)
      },
      error = function(e) {
        abort_svrep_conversion_failed(e, call)
      }
    )
    attr(result, "samplyr_reserve_units") <- attr(svy, "samplyr_reserve_units")
    return(record_systematic_variance(
      result,
      systematic_stages,
      systematic_variance,
      "generic_replicates"
    ))
  }

  # Replicate the source design before applying shared weights.
  if (identical(sample_weight_contract(x), "shared")) {
    check_no_export_stages(stages, "a sample with shared weights")
    return(svrep_from_shared_weights(
      x,
      type = type,
      systematic_variance = systematic_variance,
      dots = list(...)
    ))
  }

  check_prev_phase_unmodified(x, "as_svrepdesign")
  x <- composed_subsample(x) %||% x
  occasion_route <- occasion_export_route(x, survey_phase_info(x))
  if (
    identical(type, "rwyb") &&
      is_null(occasion_route) &&
      isTRUE(survey_phase_info(x)$is_twophase)
  ) {
    check_no_export_stages(stages, "a two-phase sample")
    return(build_rwyb_twophase_svrepdesign(x, systematic_variance, ...))
  }
  phase_info <- survey_validate_phase_support(
    x,
    allow_twophase = !is_null(occasion_route),
    fn_name = "as_svrepdesign"
  )
  if (!is_null(occasion_route) && type == "rwyb") {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build {.val rwyb} replicates for an
         occasion.",
        "i" = "{.val rwyb} replicates the selection of the master, and an
               occasion adds its activation to it.",
        "i" = "The other types replicate the occasion's primary units."
      ),
      class = "samplyr_error_occasion_replicate_type"
    )
  }
  if (
    identical(occasion_route, "ultimate_cluster") &&
      type == "mrbbootstrap"
  ) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build {.val mrbbootstrap} replicates
         for an occasion.",
        "i" = "{.val mrbbootstrap} resamples every stage, and an occasion is
               replicated by its primary units alone, so only the first stage
               would be resampled.",
        "i" = "The other generic types replicate the occasion's primary
               units."
      ),
      class = "samplyr_error_occasion_replicate_type"
    )
  }
  if (identical(occasion_route, "ultimate_cluster")) {
    check_stages_ultimate_only(stages, "an occasion")
    return(build_activation_ultimate_svrep(
      x,
      prev_phase = phase_info$prev_phase,
      type = type,
      systematic_variance = systematic_variance,
      ...
    ))
  }

  design <- get_design(x)
  stages <- check_export_stages(stages, x)
  if (!is_null(stages)) {
    return(build_stage1_svrepdesign(x, stages, type, systematic_variance, ...))
  }
  if (type == "rwyb") {
    return(build_rwyb_svrepdesign(x, systematic_variance, ...))
  }
  # The rows the design below is built from, its zero rows included.
  # The multistage bootstrap resamples every stage, so it has a zero row for
  # every empty unit. The other types resample the primary units.
  every_level <- identical(type, "mrbbootstrap")
  rows <- export_rows(
    x,
    design,
    every_level = every_level,
    below_certain = !every_level,
    notify = FALSE
  )
  spec <- export_stage_spec(rows, design, get_stages_executed(x))
  if (any(vapply(spec$stage, function(e) e$kind, "") == "rs_poisson")) {
    abort_problem(poisson_replicates_problem())
  }
  spec <- flag_probability_one(spec)
  first <- spec$stage[[1]]
  pps_safe_types <- c("subbootstrap", "mrbbootstrap")

  # Replicates do not reproduce systematic selection, and the "error" policy
  # stops here. The advice follows a successful conversion.
  systematic_stages <- systematic_approximated_stages(
    design,
    get_stages_executed(x),
    rows,
    sample = x
  )
  check_systematic <- function() {
    check_systematic_variance(
      systematic_stages,
      systematic_variance,
      approximation = "generic_replicates",
      fn_name = "as_svrepdesign",
      call = rlang::caller_env()
    )
  }
  if (identical(systematic_variance, "error")) {
    check_systematic()
  }
  # A single take-all stage keeps its full weight in every replicate.
  whole_rows <- single_stage_whole_rows(spec)
  taken_whole <- length(whole_rows) > 0L && all(whole_rows)
  # BRR, Fay and the rescaled bootstrap have no first-stage correction, so
  # they read an equal-probability first stage as with replacement.
  fpc_dropped <- identical(first$kind, "equal_wor") &&
    !(length(first$certainty) > 0L && all(first$certainty %in% TRUE)) &&
    !taken_whole &&
    (type %in%
      c("BRR", "Fay", "subbootstrap") ||
      needs_first_stage_rebuild(spec, type))
  # Probability-based types keep a first-stage correction, but minimum
  # replacement has none. An all-certain first stage has no unit to resample.
  all_certain <- (length(first$certainty) > 0L &&
    all(first$certainty %in% TRUE)) ||
    taken_whole
  # A first stage read in collapsed variance strata is with replacement already.
  collapsed <- first$strata$collapsed %||% FALSE
  pooled <- any(collapsed) &&
    all(collapsed | (first$strata$certainty %||% FALSE))
  first_draw <- design$stages[[first$stage]]$draw_spec
  read_as_wr <- ((stage_replicated_as_wr(first_draw, first$kind) &&
    !all_certain &&
    (!identical(type, "mrbbootstrap") ||
      is_dependent_hit_draw(first_draw))) ||
    fpc_dropped) &&
    !pooled
  warn_wr_first_stage <- if (read_as_wr) {
    function() {
      # Most export types read these methods as with replacement, and RWYB
      # does not support them. The hint names routes that follow the selection.
      why <- if (first$method %in% balanced_wr_methods) {
        c(
          "i" = "Under {.val {type}}, as in {.fn as_svydesign}, the hits are
                 treated this way. The hits for the integer part of a unit's
                 expected hits do not vary, so the variance is too large when
                 units exceed one expected hit. {.val rwyb} does not support
                 the method.",
          "i" = "Independent samples from {.code execute(reps = )} with
               {.code type = \"random_groups\"} repeat the selection itself."
        )
      } else if (is_pmr_draw(first_draw)) {
        c(
          "i" = "Under {.val {type}}, as in {.fn as_svydesign}, minimum
                 replacement is treated this way, so the variance ignores the
                 dependence between hits. {.val rwyb} does not support the
                 method.",
          "i" = "Under {.val gen_boot} and {.val fay_gen_rep}, the integer
                 part of each unit's expected hits is fixed and, by default, the
                 extra hits are treated as drawn with replacement. In a stratum
                 where a single unit has an extra hit, every hit is treated this
                 way.",
          if (identical(first$method, "pps_chromy")) {
            c(
              "i" = "With these types, {.code variance_options =
                     list(minimum_replacement = \"syg\")} includes the
                     dependence between the extra hits. It requires the expected
                     hits of every unit in the sample's record, which
                     {.code frame_digest = \"full\"} gives, and stops with an
                     error on a stratum with a single extra hit."
            )
          },
          "i" = "Independent samples from {.code execute(reps = )} with
               {.code type = \"random_groups\"} repeat the selection itself."
        )
      } else {
        c(
          "i" = "The variance omits the finite population correction of the
                 first stage, so it tends to be too large when first-stage
                 sampling fractions are large.",
          "i" = every_stage_hint(design, spec)
        )
      }
      warn_samplyr(
        c(
          "{.fn as_svrepdesign} with {.val {type}} treats the first stage,
         drawn with {.val {first$method}}, as drawn with replacement.",
          why
        ),
        class = "samplyr_warning_replicate_wr_first_stage"
      )
    }
  }

  svydesign_obj <- build_singlephase_svydesign(
    x,
    dots = list(),
    nest = TRUE,
    relax_pps_for_bootstrap = type %in% pps_safe_types,
    check_lonely = FALSE,
    every_level = every_level,
    below_certain = !every_level,
    # These types misread a first-stage no-correction term.
    omit_uncorrected_fpc = type %in% c("auto", "JK1", "JKn", "bootstrap")
  )
  if (identical(type, "mrbbootstrap")) {
    check_mrbbootstrap_supported(spec, design)
  }
  if (!needs_first_stage_rebuild(spec, type)) {
    check_collapsed_survey_route(spec, design, type)
  }
  warn_fpc_scales <- if (
    first_stage_fpc_scales_later_stages(svydesign_obj, spec, type)
  ) {
    function() {
      warn_samplyr(
        c(
          "{.fn as_svrepdesign} with {.val {type}} applies the first stage's
         finite population correction to the whole variance, including the
         part that later stages add.",
          "i" = "The correction reduces that part as the first-stage sampling
                 fraction grows, so the variance tends to be too small when the
                 fraction is large.",
          "i" = every_stage_hint(design, spec)
        ),
        class = "samplyr_warning_replicate_first_stage_fpc"
      )
    }
  }

  if (identical(type, "JK1") && needs_first_stage_rebuild(spec, type)) {
    abort_samplyr(
      c(
        "{.code type = \"JK1\"} requires an unstratified first stage, and the
         first stage of this sample is stratified in the replicate design.",
        "i" = "A first stage drawn with probabilities proportional to size
               without replacement, and units selected with certainty above a
               later stage, form separate strata there.",
        "i" = "Use {.code type = \"JKn\"}, which {.code type = \"auto\"} gives
               for this sample."
      ),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  # survey's own conversion stops there. A PPS first stage is converted by
  # samplyr, which gives the census its zero variance.
  if (
    type %in%
      c("auto", "JKn") &&
      taken_whole &&
      length(spec$stage[[1]]$strata$user) > 0L &&
      !needs_first_stage_rebuild(spec, type)
  ) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build {.code type = \"{type}\"} replicate
         weights for a census.",
        "x" = "Every first-stage stratum is selected in full, so the first
               stage has no sampling variance, and survey's stratified
               jackknife stops with an error.",
        "i" = "{.code type = \"bootstrap\"} or {.code type = \"rwyb\"}, or
               {.fn as_svydesign}, give this census a variance of zero."
      ),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  # survey's jackknife divides by the number of first-stage units less one,
  # so an unstratified census of one unit is given its zero variance here.
  one_unit_census <- type %in%
    c("auto", "JK1") &&
    taken_whole &&
    length(spec$stage[[1]]$strata$user) == 0L &&
    vctrs::vec_unique_count(spec$stage[[1]]$unit$id) == 1L
  call <- current_env()
  result <- tryCatch(
    withCallingHandlers(
      if (one_unit_census) {
        zero_variance_svrep(
          svydesign_obj$variables,
          1 / svydesign_obj$prob,
          "JK1",
          replicate_mse(list(...))
        )
      } else if (needs_first_stage_rebuild(spec, type)) {
        svrep_from_first_stage(svydesign_obj, spec, type, ...)
      } else if (first_stage_strata_placeholder(svydesign_obj, spec, type)) {
        svrep_from_unstratified_first_stage(svydesign_obj, type, ...)
      } else {
        survey_as_svrepdesign(svydesign_obj, type = type, ...)
      },
      # The classed warning above already reports the dropped correction, and
      # a census gets its full weight back afterwards.
      warning = function(w) {
        if (
          (fpc_dropped || taken_whole) &&
            identical(
              conditionMessage(w),
              "Finite population correction dropped in conversion"
            )
        ) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) {
      abort_svrep_conversion_failed(e, call)
    }
  )

  if (!identical(systematic_variance, "error")) {
    check_systematic()
  }
  if (!is_null(warn_wr_first_stage)) {
    warn_wr_first_stage()
  }
  if (!is_null(warn_fpc_scales)) {
    warn_fpc_scales()
  }
  result <- warn_certainty_lower_wr(
    result,
    type,
    every_stage_hint(design, spec)
  )

  result <- hold_self_representing(result, whole_rows)
  record_systematic_variance(
    compress_replicate_weights(
      pad_zero_width_replicates(result),
      list(...)[["compress"]]
    ),
    systematic_stages,
    systematic_variance,
    "generic_replicates"
  )
}

#' Convert a tbl_sample to a srvyr tbl_svy object
#'
#' Creates a [srvyr::tbl_svy] object from a `tbl_sample` by first
#' converting to a [survey::svydesign()] object via [as_svydesign()],
#' then wrapping with [srvyr::as_survey_design()].
#'
#' This method is registered on the [srvyr::as_survey_design()] generic,
#' so it is available when srvyr is loaded.
#'
#' Random-size Poisson designs (`bernoulli`, `pps_poisson`) export to a
#' `pps` survey design. These are summarized, grouped, and subset like any
#' other srvyr design, with Horvitz-Thompson Poisson variances.
#'
#' A frame stack from [stack_frames()] is rejected, since its linearized
#' export is a survey multiple-frame design, which srvyr does not convert.
#' [as_survey_rep()] gives its replicate-weight `tbl_svy`. An occasion of a
#' scheduled master is converted when [as_svydesign()] supports its export.
#' An occasion of a rotation program is rejected, and its component samples
#' are converted separately.
#'
#' @param .data A `tbl_sample` object produced by [execute()].
#' @param ... Additional arguments passed to [as_svydesign()].
#'
#' @return A `tbl_svy` object from the srvyr package.
#'
#' @examplesIf requireNamespace("srvyr", quietly = TRUE)
#' library(srvyr)
#'
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 12345)
#'
#' # Returns a tbl_svy for use with srvyr verbs
#' svy <- as_survey_design(sample)
#' svy |>
#'   group_by(region) |>
#'   summarise(mean_hh = survey_mean(households))
#'
#' @seealso [as_svydesign()] for converting to a survey.design2 object
#'
#' @family survey export
#' @exportS3Method srvyr::as_survey_design
as_survey_design.tbl_sample <- function(.data, ...) {
  rlang::check_installed(
    "srvyr",
    reason = "to convert a tbl_sample to a srvyr tbl_svy object."
  )
  check_reserve_settled(.data, "as_survey_design")

  survey_validate_phase_support(
    .data,
    allow_twophase = TRUE,
    fn_name = "as_survey_design"
  )

  svydesign_obj <- as_svydesign(.data, ...)
  if (inherits(svydesign_obj, c("twophase", "twophase2"))) {
    srvyr::as_survey_twophase(svydesign_obj)
  } else {
    srvyr::as_survey_design(srvyr_dispatchable_design(svydesign_obj))
  }
}

#' Make a survey design object dispatchable by srvyr's as_survey_design
#'
#' Adds `survey.design2` behind `pps` so srvyr finds its converter and subset
#' method while survey retains PPS dispatch.
#' @noRd
srvyr_dispatchable_design <- function(x) {
  if (inherits(x, "pps") && !inherits(x, "survey.design2")) {
    cls <- class(x)
    pos <- match("survey.design", cls)
    class(x) <- append(cls, "survey.design2", after = pos - 1L)
  }
  x
}

#' Convert a tbl_sample to a srvyr replicate-weight tbl_svy object
#'
#' Creates a [srvyr::tbl_svy] replicate design from a `tbl_sample` by first
#' converting to a `svyrep.design` object via `as_svrepdesign()`,
#' then wrapping with [srvyr::as_survey_rep()].
#'
#' A frame stack from [stack_frames()] is converted through
#' `as_svrepdesign()` like a sample. An occasion of a scheduled master is
#' converted when `as_svrepdesign()` supports its export. An occasion of a
#' rotation program is rejected, and its component samples are converted
#' separately.
#'
#' @param .data A `tbl_sample` object produced by [execute()], or a frame
#'   stack from [stack_frames()].
#' @param ... Additional arguments passed to `as_svrepdesign()`.
#'
#' @return A replicate-weight `tbl_svy` object from the srvyr package.
#'
#' @examplesIf requireNamespace("srvyr", quietly = TRUE)
#' library(srvyr)
#'
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#'
#' rep_tbl <- as_survey_rep(sample, type = "auto")
#' rep_tbl |>
#'   summarise(mean_hh = survey_mean(households, vartype = "se"))
#'
#' @seealso `as_svrepdesign()` for survey replicate-weight export
#'
#' @family survey export
#' @exportS3Method srvyr::as_survey_rep
as_survey_rep.tbl_sample <- function(.data, ...) {
  rlang::check_installed(
    "srvyr",
    reason = "to convert a tbl_sample to a srvyr replicate-weight tbl_svy object."
  )
  check_reserve_settled(.data, "as_survey_rep")

  rep_design <- as_svrepdesign(.data, ...)
  srvyr::as_survey_rep(rep_design)
}

#' @rdname as_survey_rep.tbl_sample
#' @exportS3Method srvyr::as_survey_rep
as_survey_rep.frame_stack <- function(.data, ...) {
  rlang::check_installed(
    "srvyr",
    reason = "to convert a frame stack to a srvyr replicate-weight tbl_svy object."
  )
  srvyr::as_survey_rep(as_svrepdesign(.data, ...))
}

#' @rdname as_survey_rep.tbl_sample
#' @exportS3Method srvyr::as_survey_rep
as_survey_rep.rotation_occasion <- function(.data, ...) {
  abort_rotation_occasion_export("as_survey_rep")
}

#' @rdname as_survey_design.tbl_sample
#' @exportS3Method srvyr::as_survey_design
as_survey_design.frame_stack <- function(.data, ...) {
  abort_samplyr(
    c(
      "{.fn as_survey_design} cannot wrap a frame stack.",
      "x" = "Its linearized export is a survey multiple-frame design, which
             srvyr does not convert.",
      "i" = "{.fn as_survey_rep} gives a replicate-weight {.cls tbl_svy}, and
             {.fn as_svydesign} the multiple-frame design for survey's
             functions."
    ),
    class = "samplyr_error_srvyr_unsupported"
  )
}

#' @rdname as_survey_design.tbl_sample
#' @exportS3Method srvyr::as_survey_design
as_survey_design.rotation_occasion <- function(.data, ...) {
  abort_rotation_occasion_export("as_survey_design")
}

#' Stop with an error for a sample with more phases than the export supports
#'
#' @param message The message for a two-phase sample, and `class` its
#'   condition class. The default message names the linearized export, which
#'   is the recovery for a replicate export of a sample and not for weights
#'   shared from a two-phase source.
#' @noRd
survey_validate_phase_support <- function(
  sample,
  allow_twophase = TRUE,
  fn_name = "as_svydesign",
  message = NULL,
  class = "samplyr_error_svrep_twophase_unsupported",
  call = rlang::caller_env()
) {
  phase_info <- survey_phase_info(sample)

  if (phase_info$has_three_phase) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} exports samples of at most two phases.",
        "i" = "This sample has more than two phases.",
        "i" = "The weights in {.field .weight} are the products of the weights
               of the phases."
      ),
      class = "samplyr_error_survey_multiphase_unsupported",
      call = call
    )
  }

  if (!allow_twophase && phase_info$is_twophase) {
    # Pointing to the linearized export is advice only where it exports.
    pps1 <- phase1_pps_methods(
      phase_info$prev_phase,
      kinds = c("pps_wor", "unsupported")
    )
    default_advice <- if (length(pps1) > 0L) {
      c(
        "i" = "{.fn as_svydesign} cannot export this sample either. {.fn
               survey::twophase} has no phase-1 variance estimator for {.val
               {pps1}}.",
        "i" = "Only the variance is affected, and the weights in {.field
               .weight} are unchanged. For a variance, see the ultimate-cluster
               design in {.help as_svydesign}."
      )
    } else {
      c(
        "i" = "Use {.fn as_svydesign} to export the sample as two phases by
               linearization."
      )
    }
    abort_samplyr(
      message %||%
        c("{.fn {fn_name}} cannot export a two-phase sample.", default_advice),
      class = class,
      call = call
    )
  }

  check_occasion_carries_master(sample, phase_info, fn_name, call = call)
  phase_info
}
