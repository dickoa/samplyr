#' Convert a tbl_sample to a survey design object
#'
#' Creates a [survey::svydesign()] object from a `tbl_sample`, using
#' the sampling design metadata (strata, clusters, weights, and
#' finite population corrections) captured during [execute()].
#'
#' @param x A `tbl_sample` object produced by [execute()].
#' @param ... Additional arguments passed to [survey::svydesign()], or to
#'   [survey::twophase()] for a sample exported as two phases. In
#'   particular, you can pass `pps = survey::ppsmat(joint_matrix)` to supply
#'   exact joint inclusion probabilities instead of the default Brewer
#'   approximation (see the section "Variance by selection method"). Every
#'   argument must be named, with a name the receiving function accepts, and
#'   `nest` and `method` are matched by exact name. The design arguments
#'   themselves (`ids`, `strata`, `weights`, `probs`, `fpc`, `data`, and
#'   `subset` for a two-phase sample) are derived from the sample and cannot be
#'   given here.
#' @param nest If `TRUE` (the default), relabel cluster ids to enforce
#'   nesting within strata, which suits most complex survey designs. Passed
#'   to [survey::svydesign()]. It has no effect on a sample exported with
#'   [survey::twophase()], and giving it there raises a warning.
#' @param systematic_variance What to do about the variance approximation
#'   used for systematic stages: simple random sampling for `systematic`,
#'   Brewer's for `pps_systematic`, and with replacement for
#'   `pps_systematic_mr`. `"warn"` (default) applies it and warns
#'   once per call, naming every affected stage and its approximation.
#'   `"approximate"` applies it silently, for a caller who has acknowledged
#'   it, and `"error"` refuses. Stages whose variance does not depend on the
#'   frame order are exempt, such as a census or one unit drawn in each pool,
#'   and so is a `pps_systematic` first stage exported with a `pps` object
#'   the caller supplies ([variance_estimation] lists the exemptions). The
#'   choice, the affected stages and each stage's approximation are recorded
#'   in the `"samplyr_systematic_variance"` attribute of the result.
#'   [as_svrepdesign()] takes the same argument for its own approximation of
#'   these stages.
#' @param method For two-phase samples, the variance method passed to
#'   [survey::twophase()]. One of `"full"`, `"approx"`, or `"simple"`.
#'   This argument is only accepted for two-phase samples. A materialized
#'   occasion is exported by ultimate clusters unless `method` is given, which
#'   asks for its two-phase export instead.
#' @param stages `NULL`, the default, exports every executed stage. A prefix
#'   of the executed stages, such as `1` or `1:2`, keeps those stages and
#'   treats the last as drawn with replacement within its parents, without a
#'   finite population correction, so it carries the variance of every stage
#'   below. `stages = 1` is the ultimate-cluster variance. A kept stage of
#'   random size (`bernoulli`, `pps_poisson`), or one below a certainty
#'   unit, is refused, because this treatment drops the variance of its
#'   sample size. `as_svrepdesign(x, type = "rwyb")` estimates it. A
#'   materialized occasion and a settled reserve take `stages = 1` only,
#'   which is how they are exported anyway, and a two-phase sample or one
#'   with shared weights takes none.
#'
#' @return A `survey.design2` object for single-phase and multi-stage samples
#'   and for materialized occasions, or a `twophase`/`twophase2` object for
#'   two-phase samples and for occasions exported with `method`. The `survey`
#'   package is required but not imported, so it must be installed. A sample
#'   with no rows, which a random-size draw can return under `on_empty`, is
#'   refused.
#'
#' @details
#' Every executed stage contributes one `ids` term, one `fpc` term and, when
#' stratified, one `strata` term, so [survey::svydesign()] represents the
#' multi-stage structure in its linearization (\enc{Särndal}{Sarndal} et al.
#' 1992, sec. 4.4):
#'
#' - **Cluster ids** (`ids`): the `cluster_by()` variable of a clustered
#'   stage. A stage clustered by several variables, which execution treats
#'   as one cluster id, gets one synthesized interaction column. A final
#'   unclustered stage gets a synthesized row-identity column so that its
#'   sampling variance is represented. A WR or PMR stage uses its `.draw_k`
#'   column, so each draw is an independent unit of the Hansen-Hurwitz
#'   variance. This is exact for WR and an approximation for PMR, whose
#'   draws are dependent.
#' - **Strata** (`strata`): aligned with `ids`. A stage stratified by
#'   several variables exports their cross-classification as one
#'   synthesized column. Trailing unstratified stages are omitted, and
#'   unstratified stages before a stratified stage get a constant
#'   placeholder column.
#' - **Weights** (`weights`): the `.weight` column, the product of the
#'   per-stage weights described in [sample_columns]. They are design
#'   weights. A sample whose `.weight` was edited is refused, and weights
#'   adjusted for nonresponse or calibrated are computed on the exported
#'   design, with [survey::calibrate()] or [survey::postStratify()].
#' - **FPC** (`fpc`): aligned with `ids`, on one scale for every stage.
#'   Without an unequal-probability stage drawn without replacement, an
#'   equal-probability WOR stage passes its stratum population count
#'   \eqn{N_h}, and a WR or PMR stage passes no correction. With one, every
#'   WOR stage passes its stage inclusion probability
#'   \eqn{1 / w_k = \pi_k}{1/w_k = pi_k}, and WR and PMR stages pass 0. A
#'   multi-stage design with a random-size Poisson stage is refused.
#'
#' For a two-stage stratified-cluster design with a final element stage,
#' the exported call is equivalent to:
#' ```r
#' survey::svydesign(
#'   ids     = ~ ea_id + .id_2,       # stage-1 clusters, stage-2 elements
#'   strata  = ~ region,              # stage-1 strata
#'   weights = ~ .weight,             # product of per-stage weights
#'   fpc     = ~ .fpc_pi_1 + .fpc_f_2,  # per-stage sampling fractions
#'   data    = sample,
#'   nest    = TRUE
#' )
#' ```
#'
#' # Multi-stage designs
#'
#' Exactness depends on the variance treatment available for each method
#' ([variance_estimation]). A design whose first stage is a census of PSUs
#' attributes all variance to the later stages. Executing stages
#' separately, as `stage1 <- execute(design, psu_frame, stages = 1)` then
#' `sample <- execute(stage1, listing_frame)`, still gives one multi-stage
#' design.
#'
#' An unclustered element-sampling stage *followed by further stages* is
#' not nested cluster sampling, because the later selections are
#' conditional on the realized element sample, which is phase sampling.
#' [execute()] refuses it. Express it as a
#' two-phase sample instead: execute the element stage under its first-phase
#' design, then a new second-phase design with that sample as its frame.
#'
#' A variance compares primary units, so a design whose first stage holds a
#' single unit not taken with certainty, outside any stratum, has no
#' variance estimate and is refused. That
#' covers one unit drawn from several and a single draw with replacement,
#' whose weight of one is an expected hit rather than a certainty. A
#' random-size draw (`bernoulli`, `pps_poisson`) that selects one unit is
#' refused even within a stratum, since survey's Poisson design needs at
#' least two units.
#' A census of that unit, or a recorded certainty, is exported, with no
#' first-stage variance.
#'
#' # Two-phase samples
#'
#' A *new* phase-2 `sampling_design` executed with the phase-1 `tbl_sample`
#' as its frame, as in `phase2 <- execute(design2, phase1)`, records a
#' previous-phase link, and `as_svydesign()` calls [survey::twophase()].
#' Each phase-2 row carries `.phase1_row`, the position of the phase-1 row it
#' was drawn from, and the export joins the phases on it. Neither phase needs
#' to declare an identifier, and a unit phase 1 drew more than once, such as
#' a PSU hit twice by `pps_multinomial`, links to the hit phase 2 reached.
#' Rows that a later phase-2 stage drew from a register of its own carry no
#' position, so the phases are then joined on the identifiers either phase
#' declares with [cluster_by()], which must identify the phase-1 rows phase 2
#' reaches and be constant within each phase-2 unit.
#'
#' Phase 2 may take whole phase-1 EAs, or EAs and then some of their
#' households. Each phase-2 unit must lie within one phase-1 primary unit,
#' each hit counting as one. For `method = "full"`, declare the households
#' phase 2 draws, as in `cluster_by(hh_id)`. [survey::twophase()] treats
#' phase 2 as a subset of the phase-1 rows, so a phase 2 drawn with
#' replacement is refused, and so is a phase whose rows hold a single
#' primary unit outside a stratum.
#'
#' A phase-1 stratum holding a single unit not taken with certainty has no
#' variance estimate. The default `"full"` method does not follow
#' `survey.lonely.psu`, so it is refused. `"approx"` and `"simple"` follow
#' that option, and warn under its default `"fail"`
#' (`samplyr_warning_lonely_psu`).
#'
#' The three values of `method` estimate the phase-1 part of the variance
#' differently, and `"full"` is refused where it cannot state the
#' probabilities of a phase 1 drawn with replacement.
#' [variance_estimation] compares the three, and gives the forms of the
#' two-phase variance, when they can be negative, and what a clustered
#' phase 1 needs.
#'
#' # A subsample within pools is one phase
#'
#' One shape is not exported as two phases. Phase 1's final stage draws
#' elements by `srswor` or `systematic`, and phase 2 draws the same way,
#' without clusters, with one stratum per final-stage pool of phase 1, as in
#' `stratify_by(ea_id)` when the final stage draws households within EAs. A
#' simple random subsample of a simple random sample is a simple random
#' sample, so the two phases are phase 1's multi-stage design with a smaller
#' final take. `as_svydesign()` and `as_svrepdesign()` export it that way,
#' with phase 1's strata, clusters and finite population corrections and
#' phase 2's weights, whatever phase 1's earlier stages drew. `method`
#' does not apply to it, and no row identifier is needed to link the
#' phases. Below a stage that can take a unit more than once, each hit is a
#' pool of its own. Phase 2 names it by the hit number it carries, as in
#' `stratify_by(ea_id, .phase1_draw_1)`, and is then exported this way.
#' `stratify_by(ea_id)` alone pools the hits of an EA drawn twice, and keeps
#' the two-phase route. When phase 2 is `systematic`, the final take is a
#' systematic one, and `systematic_variance` applies to it, unless phase 2
#' took every unit of every pool or one unit of each. A phase 2 stratified
#' more coarsely or more finely than the pools, clustered, or drawn with
#' unequal probabilities keeps the two-phase route.
#'
#' # Two-phase samples that are refused
#'
#' A two-phase sample, or an occasion exported with `method`, whose phase 1
#' was drawn with unequal probabilities without replacement is refused,
#' and so are `cube`, first-stage `pps_poisson` and the spatial methods.
#' Equal-probability first phases export, stratified, clustered,
#' multi-stage and with-replacement alike. The weights of a refused sample
#' are exact, so totals and means are right. [variance_estimation] gives
#' why, the replicate exports that remain, and how far an ultimate-cluster
#' approximation overstates. That approximation exports the second phase by
#' its first-stage units, as in this call:
#'
#' ```r
#' survey::svydesign(ids = ~ea_id, strata = ~region, weights = ~.weight,
#'                   data = as.data.frame(phase2))
#' ```
#'
#' # Occasions
#'
#' A materialized occasion, `execute(master, period = p)`, is exported as one
#' phase by ultimate clusters. The master's stage-1 units are the clusters,
#' its stage-1 stratification variables the strata, and the occasion's weights
#' the weights, with no finite population correction. Every later stage and
#' the activation are carried in the unit totals, so the master may have
#' been drawn by any method, with probabilities proportional to size
#' included. It is the variance rotating household surveys publish for each
#' quarter or month. Zones and variance pairs are not used, since activation
#' leaves most zones with one unit or none. [variance_estimation] gives how
#' units taken with certainty enter it.
#'
#' A window of several occasions, `execute(master, period = 1:3)`, is
#' exported the same way, with a unit's rows over the window as one cluster
#' ([panel_assignment] gives its strata and calibration), and `method` is
#' refused for it. An occasion of a master whose later stages are still drawn
#' one period or cohort at a time is exported from its own rows, and the
#' two-phase export refuses it.
#'
#' [as_svrepdesign()] replicates the same design, and [as_survey_design()]
#' follows `as_svydesign()`. `pps` is refused, and so is an occasion holding a
#' single primary unit. An occasion that activates every unit is the master's
#' own design and is exported as such.
#'
#' # Modified samples and domain analysis
#'
#' `as_svydesign()` refuses a `tbl_sample` whose rows changed after
#' [execute()], removed by [dplyr::filter()] or `[`, added, or duplicated by
#' a join, or whose design columns (`.weight`, `.weight_k`, `.fpc_k`, the
#' strata, cluster and declared variance strata columns) were overwritten,
#' dropped or renamed. A column added under a name samplyr writes itself,
#' such as `.variance_group_k`, is refused as well. The sample is compared
#' with an integrity record stored at execution, so base assignment,
#' `rbind()` and third-party verbs are caught too, and an overwrite that
#' left every value identical passes. Reordering rows, one-to-one joins,
#' new data columns and one complete replicate extracted with
#' `filter(.replicate == r)` are accepted.
#'
#' A later stage drawn from a modified sample is refused, since its weights
#' carry the change, and so is every stage drawn after it. A second phase
#' drawn from one is refused by both exports, which take the phase-1 rows as
#' the whole first phase. Random groups, which use only the replicate
#' totals, remain. To subsample the eligible units of phase 1,
#' draw phase 2 from phase 1 as executed with the eligibility column as a
#' phase-2 stratum, then subset the exported design.
#'
#' Dropping out-of-domain rows before conversion is not domain estimation.
#' The point estimate can agree, but its variance estimate is generally
#' wrong, often too small, because the domain sample size is random under
#' the design. Convert the full sample first and then subset the design:
#' ```r
#' svy <- as_svydesign(sample)
#' survey::svymean(~y, subset(svy, domain))
#' # or with srvyr:
#' as_survey_design(sample) |> filter(domain) |> summarise(...)
#' ```
#'
#' # Variance by selection method
#'
#' Which estimator each selection method reaches, how exact it is, and which
#' designs are refused are in [variance_estimation].
#'
#' `pps` takes these values. `"brewer"` is the default treatment and keeps every
#' stage. `FALSE` states that no stage is PPS, so it is refused on a design with
#' one. `"overton"`, [survey::HR()] and the matrix objects ([survey::ppsmat()],
#' [survey::poisson_sampling()]) are single-stage in survey, so a multi-stage
#' sample is exported at stage 1 with a warning. They need stage 1 drawn with
#' unequal probabilities without replacement, or by Poisson sampling with a size
#' measure. `"overton"` and [survey::HR()] assume a fixed sample size, so they
#' are refused on a Poisson stage 1, whose exact variance is the default export.
#' survey computes them on an unstratified stage only, so they are also refused
#' when stage 1 is stratified or holds a unit taken with certainty, which the
#' export places in a stratum of its own.
#' [survey::poisson_sampling()] assumes independent selections, so it is refused
#' on a fixed-size stage 1. A matrix object is indexed by row, so it also needs
#' one row per stage-1 unit, and a sample with several is refused. On a
#' fixed-size stage drawn with unequal probabilities without replacement, a
#' [survey::ppsmat()] export defaults to `variance = "YG"` unless `variance` is
#' supplied in `...`, because the Horvitz-Thompson quadratic form can be
#' negative even with an exact joint matrix. Any other `pps` value is refused. A
#' two-phase export takes no `pps`, because [survey::twophase()] does not apply
#' it to the phase-2 variance. A phase 2 drawn with unequal probabilities is
#' exported with joint probabilities computed on the phase-1 sample for the
#' methods [variance_estimation] lists, under `method = "full"`, and refused
#' otherwise.
#'
#' # Ultimate-cluster variance
#'
#' Many survey programs publish sampling errors computed as if the primary
#' units were drawn with replacement within their strata, without a finite
#' population correction. The variance of every later stage is then carried
#' by the primary-unit totals, which is why it is called the ultimate-cluster
#' variance (Hansen, Hurwitz and Madow 1953; Wolter 2007, sec. 2.4). It is
#' the variance to reproduce when a new design is compared with what an
#' earlier round published, and `as_svydesign(sample, stages = 1)` builds
#' it. A materialized occasion and a settled reserve are always exported
#' this way.
#'
#' The export keeps the first stage's strata and units, the zero rows of
#' empty primary units included. [variance_estimation] gives how a primary
#' unit taken with probability 1 enters it. A design built by hand from
#' `as.data.frame(sample)` loses the empty units and treats certainty units
#' as drawn.
#'
#' `stages = 1:k` keeps stages 1 to k - 1 with their corrections and treats
#' stage k the same way. It suits a stage whose variance cannot be
#' estimated, such as one respondent per household, which exported in full
#' leaves each household a stratum of one unit
#' (`samplyr_warning_lonely_psu`). `stages = 1:2` on a design of EAs,
#' households and one person carries the person stage in the household
#' totals and keeps the first stage's correction. Leaving out the correction
#' at stage k overstates the variance most where that stage takes a large
#' share of its units. A stratum with a single unit stops survey, as for the
#' full export, unless `options(survey.lonely.psu = )` says how to treat it.
#' So does one below a unit drawn with replacement under
#' `options(survey.use_rcpp = FALSE)` or a calibration by stage.
#'
#' # A settled reserve
#'
#' A sample whose reserve is not settled is refused, since its weights describe
#' the whole list. A settled sample is exported by ultimate clusters, with rows
#' added for the units found ineligible and for the eligible nonrespondents of a
#' pool with no respondent. [reserve_lists] gives those rows, the estimates and
#' calibrations they need, and the exports that refuse a settled reserve. A
#' sample that records the units a stage could not field is exported the same
#' way ([units_not_fielded]).
#'
#' # A shared estimation weight
#'
#' A sample from [share_weights()] carries weights for a population other
#' than the one that was selected, so it is exported as its source-target
#' contributions: one row per link, weighted by the recorded coefficient
#' times the source unit's design weight. This gives the generalized weight
#' share total exactly for any link structure (\enc{Lavallée}{Lavallee} 2007).
#' The result has more rows than the transformation returned, but no estimate
#' changes. A selected source unit linked to no target is kept as a zero row,
#' with weight 0 and `NA` in the target variables, so estimates need
#' `na.rm = TRUE` (`samplyr_warning_export_empty_parent`). An
#' unequal-probability or random-size source design is refused here, and
#' `as_svrepdesign()` replicates it, applying the sharing inside every
#' replicate.
#'
#' @references
#' Hansen, M. H., Hurwitz, W. N. and Madow, W. G. (1953). *Sample Survey
#' Methods and Theory*. Wiley.
#'
#' \enc{Lavallée}{Lavallee}, P. (2007). *Indirect Sampling*. Springer.
#'
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992). *Model
#' Assisted Survey Sampling*. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' # Stratified sample -> survey design
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#'
#' svy <- as_svydesign(sample)
#' survey::svymean(~households, svy)
#'
#' # Two-stage sample: PPS selection of EAs, then households from a listing
#' selected <- sampling_design() |>
#'   add_stage("EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 5, method = "pps_brewer", mos = households) |>
#'   add_stage("Households") |>
#'     draw(n = 8) |>
#'   execute(bfa_eas, stages = 1, seed = 2025)
#' listing <- selected |>
#'   as.data.frame() |>
#'   dplyr::reframe(hh_id = seq_len(households), .by = ea_id)
#' sample <- execute(selected, listing, seed = 2026)
#'
#' # Brewer's variance approximation at the PPS stage
#' svy <- as_svydesign(sample)
#'
#' # Half of each EA's households, kept as a second phase. It is exported as
#' # the two-stage design with a take of 4.
#' half <- sampling_design() |>
#'   stratify_by(ea_id) |>
#'   draw(n = 4) |>
#'   execute(sample, seed = 2027)
#' svy_half <- as_svydesign(half)
#'
#' # A joint-probability matrix instead, for a single-stage Sampford sample,
#' # whose matrix is exact. A matrix needs one row per stage-1 unit, and YG is
#' # the Sen-Yates-Grundy form for fixed-size sampling without replacement.
#' sampford <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 5, method = "pps_sampford", mos = households) |>
#'   execute(bfa_eas, seed = 2025)
#' jip <- joint_expectation(sampford, bfa_eas)
#' svy_joint <- as_svydesign(sampford, pps = survey::ppsmat(jip[[1]]), variance = "YG")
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
  stages = NULL
) {
  systematic_variance <- with_error_class(
    rlang::arg_match(systematic_variance),
    "samplyr_error_survey_argument"
  )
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

  if (holds_settled_reserve(x) || holds_unfielded_units(x)) {
    check_reserve_export_route(x, "as_svydesign")
    check_stages_ultimate_only(stages, ultimate_route_label(x))
    check_forwarded_args(
      enquos(...),
      owned = c("nest", "method", "systematic_variance", "stages"),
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
          "{.arg pps} is not available for {ultimate_route_label(x)}.",
          "i" = "It is exported by ultimate clusters, which
                 treats the primary units as drawn with replacement, so no
                 inclusion probability enters its variance."
        ),
        class = "samplyr_error_survey_argument"
      )
    }
    systematic_stages <- systematic_approximated_stages(
      get_design(x),
      get_stages_executed(x)[1],
      export_rows(x, notify = FALSE),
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
        census_fpc = TRUE
      ),
      systematic_stages,
      systematic_variance,
      "ultimate_cluster"
    ))
  }

  # Export shared weights through source-target contributions.
  if (identical(sample_weight_contract(x), "shared")) {
    check_no_export_stages(stages, "a sample with shared weights")
    check_forwarded_args(
      enquos(...),
      owned = c("nest", "method", "systematic_variance", "stages"),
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
          "{.arg method} is only valid when converting a two-phase sample.",
          "i" = if (
            phase1_is_fixed_one_unit(
              get_prev_phase(x)$sample
            )
          ) {
            "Phase 1 could select nothing else, so this second phase
             exports as a sample of its units, not through
             {.fn survey::twophase}."
          } else {
            "This second phase draws within each final-stage pool of
             phase 1, so it exports as phase 1's multi-stage design with a
             smaller final take, not through {.fn survey::twophase}."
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
        "{.arg method} gives the two-phase export of a single occasion.",
        "x" = "This sample pools
               {sample_occasion_phrase(x)}, and a
               window of occasions is exported by ultimate clusters only."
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
        "{.arg method} asks for the two-phase export, which reads the whole
         master as the first phase.",
        "x" = "This master's later stages are drawn one occasion at a time, and
               some are not drawn yet.",
        "i" = "Without {.arg method}, the occasion is exported by ultimate
               clusters from its own rows."
      ),
      class = "samplyr_error_occasion_provisional"
    )
  }
  # An occasion exported as one phase goes to survey::svydesign().
  to_twophase <- is_twophase &&
    !identical(occasion_route, "ultimate_cluster")

  if (identical(occasion_route, "ultimate_cluster")) {
    check_stages_ultimate_only(stages, "an occasion")
  } else if (is_twophase) {
    check_no_export_stages(stages, "a two-phase sample")
  } else {
    stages <- check_export_stages(stages, x)
    if (!is_null(stages) && !is_null(list(...)[["pps"]])) {
      abort_samplyr(
        c(
          "{.arg pps} is not available with {.arg stages}.",
          "i" = "The last kept stage is read as drawn with replacement, so
                 its inclusion probabilities do not enter the variance."
        ),
        class = "samplyr_error_survey_argument"
      )
    }
  }

  # `subset` belongs only to the two-phase branch.
  check_forwarded_args(
    enquos(...),
    owned = c("nest", "method", "systematic_variance", "stages"),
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
        "{.arg pps} is not available for an occasion's ultimate-cluster export.",
        "i" = "The export treats the occasion's primary units as drawn with
               replacement, so no inclusion probability enters its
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
        "{.arg nest} has no effect when exporting a two-phase sample.",
        "i" = "It is an argument of {.fn survey::svydesign}; a two-phase
               sample is exported with {.fn survey::twophase}, which nests
               strata within clusters unconditionally."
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

  # Inspect every contributing phase for systematic approximation, on the
  # rows the export reads. An occasion's routes read their own below.
  systematic_stages <- systematic_approximated_stages(
    design,
    stages_executed,
    if (is_null(occasion_route)) {
      export_rows(x, design, stages_executed, notify = FALSE)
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
      stages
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
  # A two-phase build refuses whole method families, so the policy is
  # checked after it, and a refused export carries no approximation advice.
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
      dots = list(...)
    )))
  }

  if (is_activation) {
    return(record_systematic(build_activation_twophase(
      x,
      prev_phase = prev_phase,
      method = method,
      dots = list(...)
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
    record_systematic(build_singlephase_svydesign(
      x,
      dots = list(...),
      nest = nest,
      relax_pps_for_bootstrap = FALSE,
      stages = stages
    ))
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
  stages = NULL
) {
  rlang::local_error_call(caller_env())
  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  df <- export_rows(x, design, stages_executed)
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
      check_lonely = check_lonely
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
        "i" = "Exporting the stage-1 design only, so later-stage sampling
             variance is not represented.",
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

  if (check_lonely) {
    warn_export_empty_parents(x, design, id_info$stage_indices)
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
  if (inherits(pps_arg, "ppsmat")) {
    check_collapsed_joint(df, design, stages_executed[1])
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
#' Creates a `svyrep.design` object from a `tbl_sample`. `"rwyb"` builds
#' Rao-Wu-Yue-Beaumont factors with the svrep package from the recorded
#' stage mechanisms, `"gen_boot"` and `"fay_gen_rep"` build factors from the
#' sample's own variance estimator, and `"random_groups"` uses the
#' replicates of `execute(reps = R)`. The other types build a
#' [survey::svydesign()] object and convert it with [survey::as.svrepdesign()].
#'
#' | Need | Type | Main limitation |
#' |---|---|---|
#' | Independent repetitions of the whole design | `"random_groups"` | Needs `execute(reps = R)` |
#' | Resampling of first-stage units | `"JKn"`, `"JK1"`, `"BRR"`, `"Fay"`, `"bootstrap"`, `"subbootstrap"` | Read nothing below stage 1, and a PPS first stage as drawn with replacement |
#' | The sampling fractions or probabilities of every stage | `"mrbbootstrap"`, `"rwyb"` | Refuse some selection methods and strata of one unit |
#' | Replicates of the sample's own variance estimator | `"gen_boot"`, `"fay_gen_rep"` | The estimator's rank, and its positive semidefinite policy |
#'
#' `type` gives each type, [variance_estimation] the estimator each
#' selection method reaches.
#'
#' @inheritParams as_svydesign
#' @param type The replicate method. The generic types, `"JK1"` to
#'   `"subbootstrap"` below, resample first-stage units within first-stage
#'   strata and use nothing below them. The last five use more of the
#'   design.
#'   - `"auto"` (default): survey's choice, `"JKn"` for a stratified first
#'     stage and `"JK1"` otherwise. A first stage drawn with probabilities
#'     proportional to size without replacement, or one holding units taken
#'     with probability 1 above a later stage, is stratified in the replicate
#'     design, so `"auto"` takes `"JKn"` for it and `"JK1"` is refused.
#'   - `"JK1"` and `"JKn"`: the delete-one jackknife of an unstratified
#'     first stage, and its stratified form (Wolter 2007, ch. 4). They keep
#'     the finite population correction of an equal-probability first stage.
#'   - `"BRR"` and `"Fay"`: balanced half-samples, with Fay's damping set by
#'     `fay.rho` (Wolter 2007, ch. 3). They need an even number of
#'     first-stage units, at least two, in every first-stage stratum, and
#'     carry no finite population correction.
#'   - `"bootstrap"`: the Canty-Davison bootstrap of first-stage units, which
#'     keeps an equal-probability first stage's correction (Canty and
#'     Davison 1999).
#'   - `"subbootstrap"`: the Rao-Wu rescaled bootstrap, with no finite
#'     population correction (Rao, Wu and Yue 1992). It accepts a PPS first
#'     stage.
#'   - `"mrbbootstrap"`: Preston's multistage rescaled bootstrap, which uses
#'     the sampling fraction of every stage (Preston 2009). It takes one
#'     fraction per stratum, so it refuses a stage drawn with unequal
#'     probabilities without replacement, and it resamples none of a
#'     stratum of one, so it refuses a unit taken with probability 1 alone
#'     in its stratum above a later stage.
#'   - `"rwyb"`: the Rao-Wu-Yue-Beaumont bootstrap of every stage (Beaumont and
#'     \enc{Émond}{Emond} 2022). It needs the svrep package and is never chosen
#'     by `"auto"`.
#'   - `"gen_boot"`: the generalized bootstrap (Bertail and Combris 1997;
#'     Beaumont and Patak 2012). Its factors have mean one and the
#'     covariance of the sample's variance estimator, built stage by stage
#'     from each stage's selection method (see "Generalized replicates"
#'     below), so the replicate variance of a total estimates that
#'     estimator. With `exact_vcov = TRUE` in `variance_options` it equals
#'     it for every total.
#'   - `"fay_gen_rep"`: Fay's generalized replication (Fay 1989), from the
#'     same estimator. It is deterministic, and the replicate variance of
#'     every total equals the estimator. The number of replicates is the
#'     order of a Hadamard matrix above the estimator's rank.
#'   - `"random_groups"`: the spread between the independent replicates of
#'     `execute(reps = R)`, for any selection method (Wolter 2007, ch. 2).
#'
#'   The jackknife and balanced types give one set of replicate weights per
#'   sample. The bootstrap types draw from the session's random stream, so
#'   set a seed before the call, and raise `replicates` through `...` until
#'   the standard errors that will be reported are stable. svrep's
#'   `estimate_boot_sim_cv()` estimates that simulation error.
#' @param ... Additional named arguments. The generic types pass them to
#'   [survey::as.svrepdesign()] and the replicate-weight generator it
#'   selects, such as `replicates`, `fay.rho`, `fpctype` or `mse`, and the
#'   types samplyr builds take the few that the sections "Arguments of the
#'   samplyr types" and "Variance options" list.
#' @param stages `NULL`, the default, or `1`, which replicates the
#'   ultimate-cluster design of `as_svydesign(x, stages = 1)`: the stage-1
#'   units are resampled within their strata, the correction is left out by
#'   choice, and no first-stage warning is raised. It is taken by the types
#'   that resample stage-1 units only, and refused with `"mrbbootstrap"`,
#'   `"rwyb"` and `"random_groups"`, and
#'   with `"gen_boot"` and `"fay_gen_rep"`.
#' @param systematic_variance What to do about the generic replicate weights
#'   built for `systematic`, `pps_systematic` and `pps_systematic_mr` stages.
#'   `"warn"` (default) builds them and warns once per call, naming every
#'   affected stage. `"approximate"` builds them silently, for a caller who has
#'   acknowledged the approximation, and `"error"` refuses. Naming a `type` is
#'   not an acknowledgment, since no type reproduces systematic selection.
#'   Census stages and stages that drew one unit in each pool are exempt, as in
#'   [as_svydesign()]. The choice and the affected stages are recorded in the
#'   `"samplyr_systematic_variance"` attribute of the result.
#'
#' @return A `svyrep.design` object from the survey package. A sample with
#'   no rows, which a random-size draw can return under `on_empty`, is
#'   refused. `"rwyb"`,
#'   `"gen_boot"`, `"fay_gen_rep"` and `"random_groups"` record their method
#'   in its `"samplyr_replication"` attribute, with the estimator's `rank`,
#'   `tau` and, for the generalized types, `exact`, whether the replicates
#'   reproduce the variance form, and `target`, the form they reproduce:
#'   `"design"`, or `"collapsed"` when a stage is estimated in collapsed
#'   variance strata.
#'   For a sample with a minimum-replacement stage, the attribute also holds
#'   `minimum_replacement`, the form taken, and `single_extra_hit_strata`,
#'   the number of strata treated as drawn with replacement because a single
#'   unit holds their extra hit.
#'   The treatment of systematic stages is recorded in
#'   `"samplyr_systematic_variance"`.
#'
#' @details
#' # What is replicated
#'
#' A single-phase sample is replicated from the design [as_svydesign()] exports,
#' multi-stage samples, shared weights, independent frame stacks and settled
#' reserves included. [units_not_fielded] names the types that replicate a
#' sample recording the units a stage could not field. Outside `"gen_boot"` and
#' `"fay_gen_rep"`, a materialized occasion is replicated by ultimate clusters,
#' and a window's replicates are calibrated on the same totals as its
#' linearized design. `"rwyb"` is refused
#' for an occasion, and `"mrbbootstrap"` for one replicated by ultimate
#' clusters. Of the two-phase samples, two shapes are replicated, a second phase
#' drawn within each final-stage pool of phase 1, which is phase 1's design with
#' a smaller final take, and a second phase of a phase 1 fixed in one primary
#' unit (every stage taken for sure, which can be a census of its elements).
#' Random groups, below, also replicate a two-phase design executed whole with
#' `reps`. `"rwyb"` replicates a two-phase sample whose second phase is one
#' Bernoulli, Poisson or SRSWOR stage: its first phase by the
#' Rao-Wu-Yue-Beaumont bootstrap, whose factors carry the first phase's
#' variance, plus an independent normal draw with the covariance the
#' two-phase form leaves to the second phase, so the replicate variance of a
#' total estimates that form. It refuses a second phase whose units hold
#' whole first-phase units, and a first-phase stage whose units each hold
#' several second-phase units. The other types refuse the other two-phase
#' samples.
#'
#' # The first stage under the generic types
#'
#' The generic types use the spread of first-stage totals within
#' first-stage strata, which carries the variance of the later stages as
#' well. That estimate needs no correction for a first stage drawn with
#' replacement, and unequal probabilities at later stages reach it through
#' the weights. It is approximate in three cases, each with a warning:
#'
#' - A PPS first stage drawn without replacement is treated as drawn with
#'   replacement, and so is an equal-probability first stage under `"BRR"`,
#'   `"Fay"` and `"subbootstrap"`, which carry no correction. The variance
#'   leaves out the first-stage correction and tends to overstate, most at
#'   large first-stage sampling fractions
#'   (`samplyr_warning_replicate_wr_first_stage`).
#' - `"JK1"`, `"JKn"` and `"bootstrap"` keep an equal-probability first
#'   stage's correction and apply it to the later stages' variance too,
#'   which understates the variance as the first-stage fraction grows
#'   (`samplyr_warning_replicate_first_stage_fpc`).
#' - The minimum-replacement methods `pps_chromy` and `pps_systematic_mr`
#'   are treated as drawn with replacement, as linearization treats them, which
#'   ignores the dependence between hits. `"mrbbootstrap"` treats them that
#'   way too, with the same warning, and `"rwyb"` refuses them.
#'
#' A first-stage unit taken with probability 1 above a later stage, by a
#' certainty rule or because its stratum is taken whole, is a stratum of
#' its own whose stage-2 units are resampled, with stage 2's correction
#' where [variance_estimation] gives it exact and as drawn with replacement
#' elsewhere (`samplyr_warning_replicate_certainty_stage_wr`). The first
#' stage is then stratified, so `"JK1"` is refused and `"auto"` takes
#' `"JKn"`. `"rwyb"` uses every stage's probabilities and needs none of
#' these treatments.
#'
#' # Censuses
#'
#' A stratum of a single stage taken whole keeps its full weight in every
#' replicate, so it adds no variance under any type. An unstratified census
#' gets two replicate columns at the full-sample weights under `"JK1"` and
#' `"auto"`, so its variance is zero and it can be shared, stacked and
#' calibrated. When every row has the same weight the replicate matrix
#' stays uncompressed, and [survey::calibrate()] then needs
#' `compress = FALSE` (survey 4.5). A stratified census is refused under
#' `"JKn"` and `"auto"`, and
#' `"bootstrap"`, `"rwyb"` and [as_svydesign()] give it a variance of zero.
#'
#' # Rao-Wu-Yue-Beaumont bootstrap
#'
#' `type = "rwyb"` supports SRS without replacement, independent draws with
#' replacement (`srswr`, `pps_multinomial`), independent Poisson selection
#' (`bernoulli`, `pps_poisson`), and combinations of these across stages.
#' Fixed-size PPS WOR (`pps_brewer`, `pps_cps`, `pps_sampford`,
#' `pps_systematic`) uses approximate joint probabilities, with a warning,
#' and equal-probability systematic stages the SRS approximation governed by
#' `systematic_variance`. Balanced, spatial, Pareto, SPS and
#' minimum-replacement methods have no mapping, and a custom method must
#' declare a supported variance family.
#'
#' Each stage keeps its own units, strata and probabilities. A stage drawn
#' with replacement resamples its draws, not distinct units, and a unit taken
#' with certainty has factor one. A stratum with one unit outside certainty
#' is refused where its variance is needed, except under Poisson sampling
#' and at the final stage under `lonely.psu = "certainty"`. A selected unit
#' with no descendant in the final sample is kept as a zero row
#' ([variance_estimation]), so estimates need `na.rm = TRUE`. With
#' `mse = TRUE` the factors use scale `1 / replicates`, and with
#' `mse = FALSE` they use `1 / (replicates - 1)`.
#'
#' # Random groups
#'
#' `type = "random_groups"` takes a sample from `execute(reps = R)` as R
#' independent samples of the same design (Wolter 2007, ch. 2). The estimate
#' is the mean of the R replicate estimates, carried by the full-sample
#' weight `.weight / R`, and its variance is their spread divided by R, with
#' R - 1 degrees of freedom. A replicate that selected nothing counts as a
#' zero estimate. Nothing is assumed about the selection method, so the
#' route suits systematic, balanced, spatial or custom stages, which no
#' other type redraws. The cost is R samples.
#'
#' The replicates must vary at every stage and phase. A sample that
#' continues one realized stage with `reps`, or replicates a later phase
#' over one realized first phase, is refused, because the shared selection's
#' variance would be left out. Replicate that stage or phase too, and
#' continue each replicate. A first phase fixed in one primary unit, every
#' stage taken for sure, such as the one unit of a one-unit population, has
#' no variance to leave out, and a later phase replicated over it is
#' accepted. A census of several primary units is not treated as fixed. The
#' sample must hold every replicate of its execution.
#'
#' # Generalized replicates
#'
#' `"gen_boot"` and `"fay_gen_rep"` start from the sample's own variance
#' estimator, one term per stage chosen from the stage's selection method,
#' and draw or build factors whose covariance is that estimator. The
#' section "Generalized replicates" of [variance_estimation] gives each
#' term, the forms of two-phase samples and occasions, the positive
#' semidefinite policy and how the factors are drawn.
#'
#' # Arguments of the samplyr types
#'
#' Every argument in `...` must be named, and `type` is matched by exact
#' name. The generic types pass them to [survey::as.svrepdesign()] and the
#' replicate-weight generator it selects, with a name one of them accepts,
#' and `design` cannot be given. `type = "rwyb"` takes only `replicates`
#' (default 500, an integer of at least 2), `mse` (default `TRUE`),
#' `compress` (default `TRUE`) and `lonely.psu`. Its value `"certainty"`
#' treats a final-stage stratum holding one unit outside certainty as taken
#' with certainty, where the default `"fail"` refuses it.
#' `"random_groups"` takes only `mse` (default `FALSE`). `"gen_boot"` takes
#' only `replicates` (default 500), `mse` (default `TRUE`), `compress`
#' (default `TRUE`) and `variance_options`, and `"fay_gen_rep"` the same
#' without `replicates`. A sample with nothing random, such as a census, has
#' every column at the full-sample weights, as many as `replicates` asks
#' for, or two for a type that takes no such number.
#'
#' # Variance options
#'
#' `variance_options` is a named list that only `"gen_boot"` and `"fay_gen_rep"`
#' take, and an entry a type does not take is refused. Each entry names the
#' form it controls and its source. The section "Generalized replicates" of
#' [variance_estimation] gives every form as a formula.
#' - `psd`: `"refuse"` refuses a variance form that is not positive
#'   semidefinite. `"project"` sets its negative eigenvalues to zero, the
#'   nearest positive semidefinite form in the Frobenius norm (Higham 1988),
#'   and warns (`samplyr_warning_psd_projected`). Projection changes the
#'   estimator and can only raise a variance. The default is `"refuse"` for
#'   one phase and `"project"` for two.
#' - `twophase`: the form of a second phase of fixed size, in a two-phase
#'   sample or an occasion. `"syg"` (default) writes the first-phase terms on
#'   pairs of units (Hidiroglou, Rao and Haziza 2009), and is positive
#'   semidefinite whenever its pair weights are nonnegative. `"ht"` is the
#'   form of \enc{Särndal}{Sarndal}, Swensson and Wretman (1992, sec. 9.3),
#'   the one [survey::twophase()] computes, and is often indefinite. Both are
#'   unbiased.
#' - `exact_vcov`: `FALSE` (default) or `TRUE`, `"gen_boot"` only. `TRUE`
#'   draws factors whose replicate covariance equals the estimator exactly,
#'   and needs more replicates than the estimator's rank.
#' - `tau`: `"auto"` (default) or one positive number, the rescaling of the
#'   factors.
#' - `max_rank`: the largest rank `exact_vcov` and `"fay_gen_rep"` accept,
#'   default 2000, and refused above it. A form with stages below the first has a rank close to its
#'   number of final units.
#' - `max_pool`: the largest two-phase component built or projected as a
#'   dense block, default 2000, and refused above it.
#' - `systematic`: the form of `systematic` and `pps_systematic` stages, and
#'   of methods registered with `variance_family = "systematic"`.
#'   `"approximate"` (default) keeps the SRS or Brewer approximation. `"sd1"`
#'   and `"sd2"` use successive differences in the order the sampler used
#'   (Wolter 2007, ch. 8; Ash 2014), read from the frame digest, which they
#'   need. At equal probabilities both are unbiased when the order is random,
#'   and they can understate along a trend. The `systematic_variance` policy
#'   applies to all three.
#' - `balanced`: the form of a `cube` or `cube_wr` stage, and of methods
#'   registered with `variance_family = "balanced"`. `"approximate"` (default)
#'   ignores the balancing and overstates as the outcome follows the
#'   balancing variables. `"deville_tille"` uses the residuals on the
#'   balancing variables (Deville and \enc{Tillé}{Tille} 2005). It estimates
#'   the variance of a total calibrated on the balancing totals, and
#'   understates for an uncalibrated one (Breidt and Chauvet 2011).
#'   `"landing"` adds the variance of the landing phase, from `landing_draws`
#'   redraws of the design on `frame`. It applies to a `cube` at the first
#'   stage of a single-phase sample and is refused elsewhere.
#' - `frame`: the frame the sample was drawn from, a data frame. `"landing"`
#'   needs it, and so do `"deville_tille"` and `"landing"` for a `cube` drawn
#'   on clusters, which was balanced on cluster sums the sample does not
#'   hold. It is compared with the frame digest of the execution and refused
#'   when its design columns, row count or row order differ. A sample
#'   executed with `frame_digest = "none"` warns
#'   (`samplyr_warning_variance_frame_unverified`). A frame that no stage
#'   reads is ignored.
#' - `landing_draws`: the number of redraws for `"landing"`, default 500.
#'   They take the `seed`, or a fixed one, so the same call gives the same
#'   weights.
#' - `neighbors`: the number of nearest sampled neighbors in the local mean
#'   form of `lpm2` and `scps` stages, default 3. Units tied with the last
#'   neighbor are included.
#' - `pps_brewer`: the form of a `pps_brewer` stratum whose joint
#'   probabilities are exact, with two draws left after its certainty units
#'   (Brewer 1975) or small enough to enumerate ([joint_expectation()] gives
#'   the sizes). `"auto"` (default) uses Sen-Yates-Grundy there when the
#'   sample was executed with `frame_digest = "full"`, and Brewer's
#'   approximation otherwise. `"approximate"` keeps Brewer's approximation,
#'   and `"syg"` requires Sen-Yates-Grundy and refuses a sample whose record
#'   does not give the joint probabilities.
#' - `seed`: one whole number, for `"gen_boot"`. The factors are drawn from
#'   it and the session's random stream is left as it was. They follow the
#'   units, not the order of the rows. With the same seed, `replicates` and
#'   options, the factors of a two-phase sample continue those of its first
#'   phase exported alone, where its form allows.
#' - `minimum_replacement`: the estimator of `pps_chromy` and
#'   `pps_systematic_mr` stages, and of methods registered with
#'   `variance_family = "pmr"`. It uses the hits beyond the whole part of each
#'   unit's expected hits, the only random ones. `"approximate"` (default)
#'   treats the units holding them as drawn with replacement, which ignores
#'   the dependence of the hits. `"brewer"` applies Brewer's approximation to
#'   them, for a frame order unrelated to the outcome. `"syg"` applies
#'   Sen-Yates-Grundy with their exact joint probabilities (Chauvet 2021). It
#'   is design-unbiased for `pps_chromy`, varies more from sample to sample,
#'   and needs `frame_digest = "full"`. It is refused for
#'   `pps_systematic_mr`, whose walk never selects some pairs together, for a
#'   registered method, and for a stratum holding a single extra hit.
#'
#' # Matched replicates of two phases
#'
#' With a `seed` in `variance_options`, the `"gen_boot"` factors of a two-phase
#' sample are built on those of its first phase. A second-phase row takes the
#' factor of its first-phase row plus an independent part for the second phase.
#' In a second-phase stratum of fixed size, the mean of those first-phase
#' factors over the stratum's second-phase units is replaced by their mean over
#' all its first-phase units. Such a stratum estimates its count as the first
#' phase does, and the replicates then do too. The variance of a second-phase
#' total is unchanged unless a part is projected, as below, and the first phase
#' exported with the same seed, `replicates` and options has matched columns, so
#' a calibration of the second phase on first-phase estimates can be recomputed
#' in every replicate, for instance by `svrep::calibrate_to_sample()` with
#' `control_col_matches = seq_len(replicates)`. The two exports can take
#' different `tau`, so their columns match in their deviations times the square
#' root of each design's `scale`, which `svrep` accounts for. Replicating the
#' first phase alone and restricting it to the second-phase rows understates the
#' variance of such an estimator as the first-phase fraction grows (Kim and Yu
#' 2011).
#'
#' The construction exists for a Bernoulli or Poisson second phase and for
#' an SRSWOR second phase. The independent part has the covariance of the
#' two-phase form, which the section "Generalized replicates" of
#' [variance_estimation] gives, less the mapped first-phase form. That difference is
#' positive semidefinite for a second phase stratified as the first or not
#' at all, whose strata have fixed first-phase counts. It can be indefinite
#' when the second-phase strata cut across the strata of the first phase,
#' and for a first phase by Poisson sampling or with unequal
#' probabilities. It then follows `psd`. By default it is projected to the
#' nearest positive semidefinite matrix, with a warning
#' (`samplyr_warning_psd_projected`): the columns stay matched, and the
#' variance of a second-phase total is at or above the form's, where the
#' unseeded export gives the form's. With `psd = "refuse"` the export has
#' no such construction and keeps the form's variance. The form must also
#' stay within `max_pool`, and with `exact_vcov` the construction needs
#' more replicates than the two phases' ranks together.
#'
#' `attr(design, "samplyr_replication")$phase1_aligned` says whether the
#' construction was used, and `phase1_projected` whether its independent
#' part was projected. When `phase1_aligned` is `FALSE` the columns are not
#' matched with the first phase's.
#'
#' # Variance by selection method
#'
#' The generic types are refused for Poisson sampling, which needs
#' `"rwyb"`, `"gen_boot"` or `"fay_gen_rep"`. LPM2 and SCPS take the local
#' mean form under `"gen_boot"` and `"fay_gen_rep"`, and bounded cube the
#' forms of a cube stage. Outside those two types, bounded cube has only
#' the generic bootstrap of `"subbootstrap"`, and of `"mrbbootstrap"` when
#' it is drawn with equal probabilities, which does not recreate its
#' constraints. Only `"random_groups"` redraws a
#' systematic start. [variance_estimation] compares the estimators by
#' selection method.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#'
#' rep_svy <- as_svrepdesign(sample, type = "auto")
#' survey::svymean(~households, rep_svy)
#'
#' # The deterministic jackknife against linearization, and a seeded
#' # bootstrap with enough replicates for a stable second decimal.
#' survey::SE(survey::svytotal(~households, rep_svy))
#' survey::SE(survey::svytotal(~households, as_svydesign(sample)))
#' set.seed(1)
#' boot <- as_svrepdesign(sample, type = "bootstrap", replicates = 500)
#' survey::SE(survey::svytotal(~households, boot))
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
#' d'un sondage. *Annales \enc{d'Économie}{d'Economie} et de Statistique*, 46.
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
#' Methods*, American Statistical Association.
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
          "i" = "The other types replicate the primary units, which carry
                 those units' rows."
        ),
        class = "samplyr_error_disposition_export"
      )
    }
    if (type %in% c("mrbbootstrap", "rwyb")) {
      abort_samplyr(
        c(
          "{.fn as_svrepdesign} cannot build {.val {type}} replicates for a
           settled reserve.",
          "x" = "{.val {type}} uses the probabilities of every stage, and the
                 settled stage's is unknown, since its respondents are a
                 random subset of a respondent count the field never
                 observed.",
          "i" = "The other types replicate the primary units, which carry
                 the settled stage in their totals."
        ),
        class = "samplyr_error_reserve_full_export"
      )
    }
    systematic_stages <- systematic_approximated_stages(
      get_design(x),
      get_stages_executed(x)[1],
      export_rows(x, notify = FALSE),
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
      check_lonely = FALSE
    )
    if (identical(type, "bootstrap")) {
      check_bootstrap_ultimate_singletons(svy, type)
    }
    call <- current_env()
    result <- tryCatch(
      if (any(attr(svy, "samplyr_census_rows"))) {
        svrep_census_kept(svy, type, ...)
      } else {
        survey::as.svrepdesign(design = svy, type = type, ...)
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
        "i" = "{.val rwyb} replicates the master's selection, and an occasion
               adds its activation on top of it.",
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
               replicated by its primary units alone, so it would read the
               first stage only.",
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
  rows <- export_rows(x, design, notify = FALSE)
  spec <- export_stage_spec(rows, design, get_stages_executed(x))
  if (any(vapply(spec$stage, function(e) e$kind, "") == "rs_poisson")) {
    abort_problem(poisson_replicates_problem())
  }
  spec <- flag_probability_one(spec)
  first <- spec$stage[[1]]
  pps_safe_types <- c("subbootstrap", "mrbbootstrap")

  # Replicates do not reproduce systematic selection, and a refusing policy
  # stops here. Advice waits for a successful conversion.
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
  # A single stage taken whole keeps its full weight in every replicate.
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
  # A first stage read in pooled variance strata is with replacement already.
  collapsed <- first$strata$collapsed %||% FALSE
  pooled <- any(collapsed) &&
    all(collapsed | (first$strata$certainty %||% FALSE))
  read_as_wr <- ((stage_replicated_as_wr(
    design$stages[[first$stage]]$draw_spec,
    first$kind
  ) &&
    !all_certain &&
    (!identical(type, "mrbbootstrap") ||
      first$method %in% dependent_hit_methods)) ||
    fpc_dropped) &&
    !pooled
  warn_wr_first_stage <- if (read_as_wr) {
    function() {
      # Every export reads minimum replacement as with replacement, and RWYB
      # refuses it, so only independent samples reflect its selection.
      why <- if (first$method %in% balanced_wr_methods) {
        c(
          "i" = "Every export but {.val gen_boot} and {.val fay_gen_rep} reads
               its hits this way, {.fn as_svydesign} included. The hits a
               unit takes for the whole part of its expected hits do not
               vary, so the variance is too large when units exceed one
               expected hit. {.val rwyb} refuses it.",
          "i" = "Independent samples from {.code execute(reps = )} with
               {.code type = \"random_groups\"} repeat the selection itself."
        )
      } else if (first$method %in% pmr_methods) {
        c(
          "i" = "Every export reads minimum replacement this way,
               {.fn as_svydesign} included, so the variance ignores the
               dependence between hits. {.val rwyb} refuses it.",
          "i" = "Independent samples from {.code execute(reps = )} with
               {.code type = \"random_groups\"} repeat the selection itself."
        )
      } else {
        c(
          "i" = "The variance leaves out the first stage's finite population
               correction, so it errs toward too large when first-stage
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
    # These types misread a first-stage no-correction term.
    omit_uncorrected_fpc = type %in% c("auto", "JK1", "JKn", "bootstrap")
  )
  if (identical(type, "mrbbootstrap")) {
    check_mrbbootstrap_supported(spec, design)
  }
  check_bootstrap_singletons(spec, design, type)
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
          "i" = "That part shrinks with the first-stage sampling fraction, so
               the variance errs toward too small when the fraction is
               large.",
          "i" = every_stage_hint(design, spec)
        ),
        class = "samplyr_warning_replicate_first_stage_fpc"
      )
    }
  }

  if (identical(type, "JK1") && needs_first_stage_rebuild(spec, type)) {
    abort_samplyr(
      c(
        "{.code type = \"JK1\"} resamples an unstratified first stage, and
         this sample's replicate design stratifies it.",
        "i" = "A first stage drawn with probabilities proportional to size
               without replacement, and units taken with probability 1 above
               a later stage, are strata of their own there.",
        "i" = "Use {.code type = \"JKn\"}, which {.code type = \"auto\"}
               picks for this sample."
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
        "{.fn as_svrepdesign} cannot give {.code type = \"{type}\"}
         replicate weights for a census.",
        "x" = "Every first-stage stratum is taken whole, so the first stage
               has no sampling variance, and survey's stratified jackknife
               stops on it.",
        "i" = "{.code type = \"bootstrap\"} or {.code type = \"rwyb\"}, or
               {.fn as_svydesign}, give this census a variance of zero."
      ),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  # survey's jackknife divides by the number of first-stage units less one,
  # so an unstratified census of one unit takes its zero variance here.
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
        survey::as.svrepdesign(design = svydesign_obj, type = type, ...)
      },
      # The classed warning above already says the correction is dropped,
      # and a census takes its full weight back afterwards.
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
#' A frame stack from [stack_frames()] is refused, since its linearized
#' export is a survey multiple-frame design, which srvyr does not convert.
#' [as_survey_rep()] gives its replicate-weight `tbl_svy`. A rotation occasion
#' is refused as [as_svydesign()] refuses it.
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
#' `as_svrepdesign()` like a sample. A rotation occasion is refused as
#' `as_svrepdesign()` refuses it.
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

#' Refuse a sample with more phases than the route can carry
#'
#' @param advice Bullets naming what to do instead, and `class` the caller's
#'   own condition class. Both are the caller's because what to do instead
#'   differs by route: the default names the linearized export, which is the
#'   answer for a sample being converted to replicate weights and is not the
#'   answer for a sample whose weights were shared from a two-phase source,
#'   where the linearized export is what raised the refusal.
#' @noRd
survey_validate_phase_support <- function(
  sample,
  allow_twophase = TRUE,
  fn_name = "as_svydesign",
  advice = NULL,
  class = "samplyr_error_svrep_twophase_unsupported",
  call = rlang::caller_env()
) {
  phase_info <- survey_phase_info(sample)

  if (phase_info$has_three_phase) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} only supports up to two-phase samples.",
        "i" = "This sample has more than two phases.",
        "i" = "Convert phases separately or collapse phases before exporting."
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
        "i" = "{.fn as_svydesign} refuses it too: phase 1 was drawn with
               {.val {pps1}}, which {.fn survey::twophase} has no variance
               treatment for at phase 1.",
        "i" = "The weights in {.field .weight} are exact for totals and
               means. For a variance, see the ultimate-cluster approximation
               in {.help as_svydesign}."
      )
    } else {
      c("i" = "Use {.fn as_svydesign} for two-phase linearization export.")
    }
    abort_samplyr(
      c(
        "{.fn {fn_name}} does not support two-phase samples.",
        advice %||% default_advice
      ),
      class = class,
      call = call
    )
  }

  check_occasion_carries_master(sample, phase_info, fn_name, call = call)
  phase_info
}
