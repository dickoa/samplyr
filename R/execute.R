#' Conditions raised during execution
#'
#' [execute()] signals five conditions when a selection cannot be realized
#' as written, because a pool has fewer units than its sample size. Each is
#' a classed condition with a `payload`, so it can be caught and inspected
#' as well as read. Each is reported once per stage and distinct finding,
#' not once per capped pool or once per replicate.
#'
#' @details
#' # Pools smaller than their sample size
#'
#' A pool with fewer units than its sample size is selected in full, so the
#' design is no longer self-weighting. [execute()] reports this once per
#' stage and distinct finding, however many pools are capped, however many
#' parent units the stage is drawn in, and however many replicates are
#' drawn. The condition depends on the event:
#'
#' \describe{
#'   \item{`samplyr_warning_size_capped`}{Some pools are smaller than their
#'     sample size, and units of the other pools are not selected. At a
#'     stage that sets `on_capped = "error"` in [draw()], [execute()] stops
#'     with `samplyr_error_size_capped` before any unit is selected, with the
#'     same `stage` and `payload` fields, counted over the candidate pools.}
#'   \item{`samplyr_warning_census`}{Every unit of the pools executed at the
#'     stage is selected, so the stage contributes no sampling variance. The
#'     warning concerns the stage: below the first stage, the pools are those
#'     of the selected parent units, and the design is a census only if
#'     every stage is. It is given when a sample size exceeds a pool, and
#'     also when every pool is selected in full for another reason: a
#'     fraction below 1 raised to the size of every pool by rounding or by
#'     `min_n`, or a stage below the first whose pools each have one unit,
#'     as when units selected at an earlier stage are subsampled as a new
#'     stage instead of a second phase. The payload then has `cause`, one of
#'     `"frac"`, `"min_n"` or `"single_unit"`. A sample size equal to the
#'     size of every pool, or `frac = 1`, requests the census and is not
#'     reported.}
#'   \item{`samplyr_warning_nominal_cap`}{A method of random size requests
#'     more units than the pool has. Capping every probability at one caps
#'     the target of the stage. The stage does not select that many units,
#'     and the realized size is usually below the cap.}
#'   \item{`samplyr_warning_poisson_shortfall`}{The expected size of a
#'     `pps_poisson` pool is more than 5% below the size it could reach,
#'     because dominant units have probability 1. The difference is measured
#'     against the reachable target, so for a pool whose target is already
#'     reduced by its population, only the further reduction is counted. See
#'     [draw()].}
#'   \item{`samplyr_message_allocation_capped`}{A feasible allocation is
#'     redistributed from a stratum selected in full to other strata. The
#'     condition is a message, because the allocation total is still
#'     reached, and it can be silenced in simulations with
#'     `suppressMessages()`.}
#' }
#'
#' The check of `on_capped = "error"` covers every pool from which the stage
#' would select if its parent unit were selected, so whether a design runs
#' does not depend on the seed. An allocation total above the population of
#' the stage counts as capped. A stratum that an allocation method selects
#' in full, with its surplus given to other strata, does not count, because
#' the total is reached, and neither does a `min_n` above the population
#' with `frac`, which makes that stratum a census. [execute()] checks a
#' stage when it receives the frame of that stage, so in an execution by
#' stages, a later stage is checked by the call that executes it.
#' [validate_frame()] and [exante_expectation()] stop with the same error,
#' and [frame_summary()] still reports the capped pools.
#'
#' # Other conditions with a payload
#'
#' Six more conditions are reported in the same way, once per stage with a
#' `payload`, although no pool is capped.
#'
#' \describe{
#'   \item{`samplyr_message_singleton_pool`}{Names the strata of a
#'     fixed-size design without replacement in which one unit is selected
#'     outside certainty. One unit selected outside certainty provides no
#'     within-stratum variance estimate: survey stops with an error on such
#'     a stratum, and the export gives a warning. The condition is a message because one unit per stratum can
#'     be the design. The payload has `pool_keys` and `n_singleton`, the
#'     number of such strata, each counted once in every parent unit that
#'     contains it. When the sizes come from `stratify_by(alloc = )`, `n` is
#'     a total shared by the strata, so a small stratum can receive one unit,
#'     and the message names the method. Without `alloc`, `n` is the sample
#'     size of each stratum. `min_n` bounds the whole sample size of a
#'     stratum, certainty units included, and
#'     `stratify_by(variance_strata = )` collapses such strata for the
#'     variance.}
#'   \item{`samplyr_message_certainty_selected`}{Names the pools in which a
#'     fixed-size PPS draw without replacement selects units with certainty,
#'     because their share of the size of the pool is above `1 / n`, as
#'     described in [draw()]. The condition is a message, because such
#'     units are part of the design. A stage that declares `certainty_size`
#'     or `certainty_prop` states its rule and is not reported, and neither
#'     is a pool selected in full. The payload has `pool_keys`, `n_certain`,
#'     the number of such units, and `n_pools`.}
#'   \item{`samplyr_message_panel_certainty`}{Given for a number of panels,
#'     `panels = k`, that keeps certainty units in a separate pool. Such
#'     units are active at every occasion once a schedule rotates the panels,
#'     and the panel sizes of their stratum can differ by two. The message
#'     refers to [subrounds()] for a division visited once, such as fieldwork
#'     months. A schedule states the rotation and is not reported. The
#'     payload has `pool_keys`, `n_certainty` and `n_pools`.}
#'   \item{`samplyr_message_absent_strata`}{Names the strata to which an
#'     explicit `n`, a named vector or a data frame, gives a positive sample
#'     size but that a selected parent unit does not contain, such as a
#'     province with no urban EA under
#'     `n = data.frame(urban_rural = c("Urban", "Rural"), n = c(2, 2))`. The
#'     sample size of that parent unit is then below the total of the
#'     table. The condition is a message, because a parent unit can lack a
#'     category by design. The payload has `pool_keys`, each a parent unit
#'     and the stratum it lacks, and `n_absent`, the number of such pairs. A
#'     stratum absent from the whole stage is an error
#'     (`samplyr_error_alloc_unknown_strata`).}
#'   \item{`samplyr_message_allocation`}{Given by [validate_frame()] when
#'     `stratify_by(alloc = )` divides a total `n`. It gives the sample size
#'     of each stratum, or their range when the stage has several parent
#'     units, and reports strata with equal remainders, which receive the
#'     extra units by larger target, then in the order of their labels. The
#'     `tied` column of `frame_summary(design, frame, detail = "pool")`
#'     marks them. Without `alloc`, `n` would be the sample size of each
#'     stratum. The condition has `stage` and a payload with `alloc`, `n`,
#'     `n_parents`, `n_tied`, `pool_keys` and `sizes`, and no `operation`.}
#'   \item{`samplyr_message_prn_repeated_parent`}{Reports a stage drawn on
#'     permanent random numbers below a stage that can select a unit more
#'     than once. A stage can do so when a pool has two draws or more beyond
#'     its certainty units, and under minimum replacement only when a unit is
#'     also expected more than once. Every hit of such a unit then gives the
#'     same subsample. The weights are valid, but the hits are dependent, so
#'     the variance exports and [joint_expectation()] stop with an error on
#'     the sample (`samplyr_error_prn_repeated_parent`), and on the sample of
#'     a later phase drawn from it. A later phase drawn on permanent random
#'     numbers stops with the same error when the rows of two hits have the
#'     same numbers. A stage that selects every unit is not reported, and
#'     neither is a frame that contains the hit number `.draw_k` of each such
#'     stage with different numbers for each hit. The condition has `stage`
#'     and `operation`, and no payload.}
#' }
#'
#' # Empty units, replicates and seeds
#'
#' A selected unit with no rows in the frame of the next stage is reported
#' in the same way under `on_empty = "warn"` in the [draw()] of that stage,
#' with `samplyr_warning_empty_parent` and the payload fields `pool_keys`
#' and `n_empty`. Under `"warn"` or `"silent"`, the unit stays in the design
#' with no unit selected under it, and contributes zero to every total. It
#' is recorded in the sample, counted by [summary()][summary.tbl_sample],
#' exempt from the checks
#' of incomplete registers in [validate_frame()] and [execute()], and,
#' under `"warn"`, named by [as_svydesign()] at export. A primary unit left
#' without rows is exported as zero rows, which keep it in the variance, as
#' described in [variance_estimation]. Under `"error"`, [execute()] stops
#' with `samplyr_error_frame_missing_parent`. `on_empty` is part of the
#' design, so for a unit found empty after the earlier stages are drawn,
#' declare the design again with `on_empty`. When the earlier stages are
#' executed again with the same seed, the same units are selected.
#'
#' A replicated execution with empty replicates cannot be the input of a
#' later call of [execute()], a new phase or a continuation of stages. The
#' call stops with `samplyr_error_empty_phase_replicate`, so that later
#' results are not conditioned on the nonempty replicates. Handle the empty
#' replicates explicitly, for example by executing each nonempty replicate
#' separately and accounting for the empty ones in the analysis.
#'
#' When a continuation or a new phase is executed with a seed used by an
#' earlier call of its sample, the random number stream restarts, so the two
#' selections are not independent. A replicated call uses the replicate seeds
#' drawn from its `seed`, and a replicate extracted from a stack uses its
#' replicate seed. [execute()] stops with `samplyr_error_stage_seed_reused`
#' when both calls use one seed and each has at least one stage that uses the
#' random number stream of the session, which excludes a stage on permanent
#' random numbers. Panel assignment is not counted as a draw, and the seeds
#' of occasion draws are not compared.
#'
#' The conditions on this page are not all the conditions of [execute()].
#' Panel assignment has its own warning, `samplyr_warning_panel_small_pool`,
#' described with `small_pool` in [panel_assignment]. It concerns a pool too
#' small to rotate rather than too small to select from, is given once for
#' the assignment rather than per stage, and has no `payload`.
#'
#' # Payload fields
#'
#' The conditions of aggregated selection findings, from capping to
#' `samplyr_warning_empty_parent`, have `stage`, an `operation` that names
#' the event, and a `payload` of aggregated detail. The allocation, PRN and
#' panel-certainty messages differ, as their entries above state. A payload
#' field has the same meaning for every event:
#'
#' \describe{
#'   \item{`pool_keys`}{The pools affected, qualified by their parent unit,
#'     so a stratum capped in three clusters gives three pools, not one.}
#'   \item{`n_capped`, `n_pools`}{The number of pools affected, and of pools
#'     executed.}
#'   \item{`n_requested`}{The number of units requested by the stage.}
#'   \item{`n_actual`}{The number of units selected.}
#'   \item{`n_available`}{The number of units that the stage could reach.}
#'   \item{`n_reachable`}{The target after any bound by the population,
#'     against which a `pps_poisson` shortfall is measured.}
#'   \item{`n_expected`}{The resolved expected size of a stage of random
#'     size.}
#'   \item{`n_clipped`}{The number of units whose computed probability
#'     exceeded one. Units selected by a `certainty_size` or
#'     `certainty_prop` rule have probability one by that rule and are not
#'     counted.}
#'   \item{`n_moved`}{The number of units redistributed by an allocation
#'     method.}
#'   \item{`n_singleton`, `n_certain`, `n_empty`, `n_absent`, `alloc`,
#'     `cause`}{The fields of the conditions described above.}
#'   \item{`n_replicates`, `varied`, `n_keyed`}{The number of replicates
#'     that reported the finding, and whether they reported it identically.
#'     When `varied` is `TRUE`, `pool_keys` is the union over those
#'     replicates, the counts describe the first replicate that reported the
#'     finding, `n_keyed` is the number of pool keys affected in that
#'     replicate, and the printed message states it.}
#' }
#'
#' Replicates are classified before they are combined, so a replicated
#' execution whose replicates have different outcomes reports each one. A
#' design that selects every cluster in some replicates and has capped pools
#' in others gives both `samplyr_warning_census` and
#' `samplyr_warning_size_capped`, each with only its own pools. The number
#' of conditions counts distinct findings, not replicates.
#'
#' A field that the event does not record is `NA`, never zero.
#'
#' # Reading capping after execution
#'
#' `frame_digest` defaults to `"summary"`, so capping is usually read in the
#' `capped` column of `frame_summary(sample, detail = "pool")`. The column
#' compares the target of each pool with its population, so a method of
#' random size whose realized size is below its target is never reported as
#' capped. A digest read with a design that does not record the stage has
#' `capped` equal to `NA` where the realized size is below the target,
#' because the two cases cannot be distinguished without the design.
#'
#' `capped` marks the pools that could not supply their target, so it
#' agrees pool by pool with `samplyr_warning_size_capped`. It does not mark a
#' stratum whose target an allocation method already reduced to its
#' population, because the digest records the target after that reduction.
#' The conditions report allocation capping and a census of the stage.
#'
#' Under `frame_digest = "none"`, there is no digest, and the condition is
#' the only record. To capture it, use a calling handler, because
#' `tryCatch()` unwinds and loses the sample, `suppressWarnings()` loses the
#' payload, and `rlang::catch_cnd()` loses the sample:
#'
#' ```r
#' capped <- NULL
#' sample <- withCallingHandlers(
#'   design |> execute(frame, seed = 1, frame_digest = "none"),
#'   samplyr_warning_size_capped = function(w) {
#'     capped <<- w$payload$pool_keys
#'     invokeRestart("muffleWarning")
#'   }
#' )
#' ```
#'
#' # Error classes
#'
#' Every error of the package has a class that inherits `samplyr_error`, so
#' `tryCatch(..., samplyr_error = )` catches any of them. Warnings and
#' messages inherit `samplyr_warning` and `samplyr_message` in the same way.
#' The help pages of the functions describe each error in words. The lists
#' below give the classes that a script is most likely to catch, with the
#' functions that raise them and the condition. For an error not listed,
#' `class()` of the caught condition gives its class.
#'
#' ## Designs and frames
#'
#' \describe{
#'   \item{`samplyr_error_stage_closed`}{[stratify_by()], [cluster_by()] and
#'     [draw()] stop with this error on a `stratify_by()`, `cluster_by()` or
#'     second `draw()` on a stage that already has its `draw()`.}
#'   \item{`samplyr_error_draw_string_column`}{[draw()] stops with this error on
#'     a column argument given as a quoted string.}
#'   \item{`samplyr_error_draw_argument`}{[draw()], [execute()] and
#'     [validate_frame()] stop with this error on an argument of `draw()` that
#'     cannot be satisfied, such as a main sample size below 2 with a reserve in
#'     a pool larger than the main sample.}
#'   \item{`samplyr_error_frame_count`}{[execute()] and [joint_expectation()]
#'     stop with this error on a number of frames that is neither one nor one
#'     per stage.}
#'   \item{`samplyr_error_frame_invalid`}{[validate_frame()] and [execute()]
#'     stop with this error on missing, `NA` or mistyped values in a column used
#'     by a stage, on any unit that the stage can reach.}
#'   \item{`samplyr_error_frame_incomplete_register`}{[validate_frame()] stops
#'     with this error on a unit that a stage can reach with no rows in the
#'     register of the next stage, under `on_empty = "error"`.}
#'   \item{`samplyr_error_frame_missing_parent`}{[execute()] stops with this
#'     error on a selected unit with no rows in the next frame, under `on_empty
#'     = "error"`.}
#'   \item{`samplyr_error_stage_seed_reused`}{[execute()] stops with this error
#'     on a continuation or new phase executed with the seed of an earlier call
#'     of its sample.}
#'   \item{`samplyr_error_phase_key_ambiguous`}{[execute()] and [as_svydesign()]
#'     stop with this error on phase identifiers that are not constant within a
#'     phase-2 unit.}
#'   \item{`samplyr_error_stage_parent_id`}{[execute()] and [frame_summary()]
#'     stop with this error on a stage that selects elements, with stages below
#'     it.}
#'   \item{`samplyr_error_prn_repeated_parent`}{[as_svydesign()],
#'     [as_svrepdesign()] and [joint_expectation()] stop with this error on a
#'     stage drawn on PRNs below a stage that can select a unit more than once,
#'     in its phase or an earlier one, where the hits of a unit have the same
#'     PRNs.}
#'   \item{`samplyr_error_prn_shared`}{[execute()] stops with this error on a
#'     stage whose permanent random numbers equal, on a row, the value on
#'     which its unit was selected at a stage above.}
#'   \item{`samplyr_error_panel_stage_reserve`}{[execute()] stops with this
#'     error on panels assigned at the stage that sets `reserve`.}
#'   \item{`samplyr_error_modified_sample`}{[as_svydesign()] and the other
#'     exports stop with this error on a sample whose rows or design columns
#'     were changed after execution, or a stage drawn from such a sample.}
#'   \item{`samplyr_error_joint_frame_mismatch`}{[joint_expectation()] stops
#'     with this error on a frame that differs from the frame from which the
#'     sample was drawn.}
#'   \item{`samplyr_error_joint_method_unsupported`}{[joint_expectation()] stops
#'     with this error on a stage without joint probabilities, such as one PSU
#'     per zone or `cube_wr`.}
#'   \item{`samplyr_error_exante_unsupported`}{[exante_digest()] and
#'     [frame_summary()] stop with this error on a design whose pools depend on
#'     the realization, such as a stage below a stage drawn with replacement.}
#'   \item{`samplyr_error_size_capped`}{[execute()], [validate_frame()] and
#'     [exante_expectation()] stop with this error on a pool smaller than its
#'     sample size at a stage that sets `on_capped = "error"`.}
#' }
#'
#' ## Allocation and selection
#'
#' \describe{
#'   \item{`samplyr_error_alloc_unused_aux`}{[stratify_by()] stops with this
#'     error on an allocation input that the method does not use.}
#'   \item{`samplyr_error_alloc_min_infeasible`}{[execute()] stops with this
#'     error on a `min_n` that the allocation total cannot satisfy.}
#'   \item{`samplyr_error_alloc_max_infeasible`}{[execute()] stops with this
#'     error on a `max_n` with which the allocation total cannot be reached.}
#'   \item{`samplyr_error_alloc_unknown_strata`}{[execute()] and
#'     [validate_frame()] stop with this error on a size in `n` or `frac` for a
#'     stratum to which no reachable unit belongs.}
#'   \item{`samplyr_error_alloc_named_n_with_alloc`}{[draw()] stops with this
#'     error on a named or data-frame `n` together with `alloc`.}
#'   \item{`samplyr_error_svyplan_total_per_stratum`}{[draw()] stops with this
#'     error on a svyplan size that gives one total for a stage stratified
#'     without `alloc`.}
#'   \item{`samplyr_error_svyplan_multivariable_strata`}{[draw()] stops with
#'     this error on a svyplan plan without the columns of a stage stratified by
#'     several variables.}
#'   \item{`samplyr_error_chance_rounding`}{[execute()] stops with this error on
#'     a balanced draw whose pool cannot keep its sample size after inclusion
#'     probabilities near 1 are rounded.}
#'   \item{`samplyr_error_mos_zero_sum`}{[execute()] and [validate_frame()] stop
#'     with this error on a pool drawn by size with no positive measure of
#'     size.}
#'   \item{`samplyr_error_mos_too_few_positive`}{[execute()] and
#'     [validate_frame()] stop with this error on fewer units of positive size
#'     than the sample size, in a draw by size without replacement.}
#'   \item{`samplyr_error_variance_strata_mapping`}{[execute()],
#'     [validate_frame()] and [variance_estimators()] stop with this error on
#'     variance strata missing where a stratum has units selected outside
#'     certainty.}
#'   \item{`samplyr_error_variance_strata_split`}{[execute()],
#'     [validate_frame()] and [variance_estimators()] stop with this error on
#'     variance strata that vary within a design stratum.}
#'   \item{`samplyr_error_variance_strata_singleton`}{[execute()],
#'     [validate_frame()] and [variance_estimators()] stop with this error on a
#'     variance stratum with units selected outside certainty but fewer than
#'     two such units.}
#'   \item{`samplyr_error_variance_strata_unsupported`}{[stratify_by()] and the
#'     exports stop with this error on variance strata with a method or an
#'     export that does not use them.}
#' }
#'
#' ## Linearized exports
#'
#' \describe{
#'   \item{`samplyr_error_survey_argument`}{[as_svydesign()] and
#'     [as_svrepdesign()] stop with this error on an argument that the export of
#'     the sample does not accept, such as `pps` for an occasion or `stages` for
#'     a two-phase sample.}
#'   \item{`samplyr_error_survey_empty_sample`}{[as_svydesign()],
#'     [as_svrepdesign()], [design_effect()], [effective_n()] and [varcomp()]
#'     stop with this error on a sample with no rows.}
#'   \item{`samplyr_error_export_one_unit`}{[as_svydesign()] stops with this
#'     error on a first stage with a single unit not selected with certainty, or
#'     a first stage of random size that selected one unit.}
#'   \item{`samplyr_error_lonely_psu`}{[as_svydesign()] stops with this error on
#'     a phase-1 stratum of one unit under `method = "full"`.}
#'   \item{`samplyr_error_pps_argument`}{[as_svydesign()] stops with this error
#'     on a `pps` value that the export does not accept.}
#'   \item{`samplyr_error_pps_rows_per_psu`}{[as_svydesign()] stops with this
#'     error on a `pps` matrix with a sample that has several rows per stage-1
#'     unit.}
#'   \item{`samplyr_error_custom_random_wor_export`}{[as_svydesign()] stops with
#'     this error on a registered method of random size that is not declared as
#'     Poisson sampling.}
#'   \item{`samplyr_error_twophase_bridge`}{[as_svydesign()] stops with this
#'     error on phase identifiers that do not identify the phase-1 rows reached
#'     by phase 2.}
#'   \item{`samplyr_error_phase_cluster_spans_psu`}{[as_svydesign()] stops with
#'     this error on a phase-2 unit that spans several phase-1 primary units.}
#'   \item{`samplyr_error_twophase_phase1_pps`}{[as_svydesign()] stops with this
#'     error on a two-phase sample whose phase 1 was drawn with unequal
#'     probabilities without replacement.}
#'   \item{`samplyr_error_twophase_phase2_pps`}{[as_svydesign()] stops with this
#'     error on a two-phase sample given `pps`, or a phase 2 drawn by a method
#'     that the export does not support.}
#'   \item{`samplyr_error_twophase_phase2_wr`}{[as_svydesign()] stops with this
#'     error on a phase 2 drawn with replacement.}
#'   \item{`samplyr_error_twophase_stage_probs`}{[as_svydesign()] stops with
#'     this error on a phase 1 drawn with replacement above a later stage, under
#'     `method = "full"`.}
#'   \item{`samplyr_error_twophase_wr_subsample`}{[as_svydesign()] stops with
#'     this error on a phase 2 that subsamples clusters drawn with replacement,
#'     under `method = "full"`.}
#'   \item{`samplyr_error_occasion_phase1_pps`}{[as_svydesign()] stops with this
#'     error on an occasion exported with `method` whose master was not drawn
#'     with equal probabilities and a fixed sample size at every stage.}
#'   \item{`samplyr_error_occasion_provisional`}{[as_svydesign()] stops with
#'     this error on the two-phase export of an occasion whose later stages are
#'     not all drawn.}
#'   \item{`samplyr_error_occasion_one_unit`}{[as_svydesign()] stops with this
#'     error on an occasion with a single primary unit.}
#'   \item{`samplyr_error_occasion_poisson`}{[as_svydesign()] and the generic
#'     types of [as_svrepdesign()] stop with this error on an occasion whose
#'     primary units are drawn by Poisson sampling.}
#'   \item{`samplyr_error_reserve_unsettled`}{[as_svydesign()] and the other
#'     exports stop with this error on a sample whose reserve is not finalized.}
#'   \item{`samplyr_error_sample_incomplete`}{[design_effect()] and
#'     [effective_n()] stop with this error on a sample with stages still to be
#'     drawn.}
#'   \item{`samplyr_error_srvyr_unsupported`}{[srvyr::as_survey_design()] stops
#'     with this error on a frame stack, whose multiple-frame design srvyr does
#'     not convert.}
#' }
#'
#' ## Replicate exports
#'
#' \describe{
#'   \item{`samplyr_error_svrep_conversion_failed`}{[as_svrepdesign()] stops
#'     with this error on a design that the chosen replicate type cannot
#'     convert.}
#'   \item{`samplyr_error_genrep_unsupported`}{[as_svrepdesign()] stops with
#'     this error on a design or argument that `"gen_boot"` and `"fay_gen_rep"`
#'     do not accept.}
#'   \item{`samplyr_error_svrep_twophase_unsupported`}{[as_svrepdesign()] stops
#'     with this error on a two-phase sample of a form that no replicate type
#'     accepts.}
#'   \item{`samplyr_error_occasion_replicate_type`}{[as_svrepdesign()] stops
#'     with this error on an occasion with `"rwyb"`, or an occasion replicated
#'     by ultimate clusters with `"mrbbootstrap"`.}
#'   \item{`samplyr_error_rwyb_singleton`}{[as_svrepdesign()] stops with this
#'     error on a stratum of one unit outside certainty, whose variance RWYB
#'     requires.}
#'   \item{`samplyr_error_rwyb_missing_parents`}{[as_svrepdesign()] stops with
#'     this error on a sample that does not record the pools left empty by its
#'     later stages.}
#'   \item{`samplyr_error_random_groups_input`}{[as_svrepdesign()] stops with
#'     this error on random groups on a sample that does not contain every
#'     replicate of its execution.}
#'   \item{`samplyr_error_random_groups_shared`}{[as_svrepdesign()] stops with
#'     this error on random groups over a selection shared by the replicates.}
#'   \item{`samplyr_error_variance_options`}{[as_svrepdesign()] stops with this
#'     error on a `variance_options` entry that the type does not accept.}
#'   \item{`samplyr_error_variance_indefinite`}{[as_svrepdesign()] stops with
#'     this error on a variance form that is not positive semidefinite under
#'     `psd = "no_projection"`.}
#'   \item{`samplyr_error_variance_rank_limit`}{[as_svrepdesign()] stops with
#'     this error on an estimator rank above `max_rank`.}
#'   \item{`samplyr_error_variance_block_too_large`}{[as_svrepdesign()] stops
#'     with this error on a two-phase component above `max_block`.}
#'   \item{`samplyr_error_variance_sort_unavailable`}{[as_svrepdesign()] stops
#'     with this error on a sample without a frame digest under successive
#'     differences.}
#'   \item{`samplyr_error_variance_columns_missing`}{[as_svrepdesign()] stops
#'     with this error on a sample without the balancing columns under `balanced
#'     = "deville_tille"`.}
#'   \item{`samplyr_error_variance_balanced_rank`}{[as_svrepdesign()] stops with
#'     this error on a stage with no more units than balancing constraints.}
#'   \item{`samplyr_error_variance_method_unsupported`}{[as_svydesign()] and
#'     [as_svrepdesign()] stop with this error on a stage whose selection method
#'     or declared constraints have no variance form for the chosen export, such
#'     as `scps` or `lpm2` under linearization, or `balanced = "landing"`
#'     outside a `cube` stage.}
#'   \item{`samplyr_error_variance_frame_mismatch`}{[as_svrepdesign()] stops
#'     with this error on a frame in `variance_options` that differs from the
#'     recorded frame.}
#'   \item{`samplyr_error_variance_joint_unavailable`}{[as_svrepdesign()] stops
#'     with this error on a record without the joint probabilities under
#'     `pps_brewer = "syg"` or `minimum_replacement = "syg"`.}
#'   \item{`samplyr_error_variance_singleton`}{[as_svrepdesign()] stops with
#'     this error on a stratum with a single extra hit under
#'     `minimum_replacement = "syg"`.}
#' }
#'
#' ## Multiple frames, panels and files
#'
#' \describe{
#'   \item{`samplyr_error_stack_frames_membership_conflict`}{[stack_frames()]
#'     stops with this error on a unit with different memberships in two
#'     components.}
#'   \item{`samplyr_error_stack_frames_membership_missing`}{[stack_frames()]
#'     stops with this error on a sampled unit whose membership in a frame is
#'     unknown, and [as_svrepdesign()] on a finalized reserve list without its
#'     membership columns.}
#'   \item{`samplyr_error_frame_stack_coupled`}{[as_svydesign()] and
#'     [as_svrepdesign()] stop with this error on a stack whose frames were
#'     drawn on the same permanent random numbers.}
#'   \item{`samplyr_error_survey_multiframe_sizes`}{[as_svrepdesign()] stops
#'     with this error on a component without the frame size that a
#'     multiple-frame export requires.}
#'   \item{`samplyr_error_survey_multiframe_stages`}{[as_svydesign()] stops with
#'     this error on a component drawn in several stages.}
#'   \item{`samplyr_error_survey_multiframe_unsupported`}{[as_svydesign()]
#'     and [as_svrepdesign()] stop with this error on a stack that they do not
#'     export, as described in [as_svydesign.frame_stack()] and
#'     [as_svrepdesign.frame_stack()].}
#'   \item{`samplyr_error_register_mismatch`}{[stack_frames()] stops with
#'     this error on a register given with [exante_overlaps()] whose row
#'     count, design columns, selection pools or first-order values differ
#'     from those of the frame recorded by its component.}
#'   \item{`samplyr_error_share_weights_keys`}{[share_weights()] stops with this
#'     error on keys that do not identify the rows of their table.}
#'   \item{`samplyr_error_weight_contract`}{[joint_expectation()], [varcomp()],
#'     [execute()] and the panel verbs stop with an error of this class on a
#'     sample with shared weights, whose weights are estimation weights and
#'     not design weights.}
#'   \item{`samplyr_error_occasion_master_mismatch`}{[stack_periods()] stops
#'     with this error on elements drawn from different masters or from
#'     different draws of one cohort.}
#'   \item{`samplyr_error_program_plan_panels`}{[rotation_program()] stops with
#'     this error on a plan intended to be drawn by panels, drawn in full.}
#'   \item{`samplyr_error_disposition_stage`}{[execute()] stops with this error
#'     on a stage that cannot be recorded with `response_status`: the last
#'     stage, a stage already recorded, a second phase or a sample drawn in
#'     panels.}
#'   \item{`samplyr_error_disposition_codes`}{[execute()] stops with this error
#'     on codes or sizes that a record cannot use.}
#'   \item{`samplyr_error_disposition_export`}{[as_svydesign()],
#'     [as_svrepdesign()], [share_weights()], [stack_frames()] and [varcomp()]
#'     stop with this error on a function that would build the stages of units
#'     recorded as not fielded.}
#'   \item{`samplyr_error_program_cohort_schedule`}{[rotation_program()] stops
#'     with this error on a master whose panels have several cohorts, that
#'     enters after period 1 or is scheduled by another schedule than its own.}
#'   \item{`samplyr_error_serialize_unsupported`}{[write_design()],
#'     [design_json()] and [read_design()] stop with this error on a value that
#'     a design file cannot store exactly: identifiers outside the exact integer
#'     range, a control expression other than bare columns with `desc()` or
#'     `serp()`, a value of another class, overlaps from [exante_overlaps()], or
#'     a weight-share record of another version.}
#'   \item{`samplyr_error_receipt_chained`}{[replay_design()] stops with this
#'     error on a chained receipt that does not record its earlier calls.}
#'   \item{`samplyr_error_receipt_no_seed`}{[replay_design()] stops with this
#'     error on a call executed without a seed that used random numbers.}
#'   \item{`samplyr_error_replay_frame_count`}{[replay_design()] stops with this
#'     error on a wrong number of frames.}
#'   \item{`samplyr_error_replay_occasion`}{[replay_design()] stops with this
#'     error on a record whose panels and pools contradict each other.}
#'   \item{`samplyr_error_replay_phase_frame`}{[replay_design()],
#'     [design_json()] and [write_design()] stop with this error on a first
#'     recorded call given the wrong input: a frame for a phase drawn from a
#'     modified sample, or a sample for a call that was drawn from a frame.}
#'   \item{`samplyr_error_replay_replicate`}{[replay_design()] stops with this
#'     error on a recorded replicate that the call did not draw.}
#'   \item{`samplyr_error_panel_record_unsupported`}{[replay_design()] stops
#'     with this error on a panel record of an algorithm or version unknown to
#'     this version of samplyr.}
#'   \item{`samplyr_error_panel_record_malformed`}{[replay_design()] stops with
#'     this error on a panel record without a field required by its version.}
#' }
#'
#' A stack whose frames have the same permanent random number for some of
#' their common units, fewer than most, is accepted. Its exports give the
#' warning `samplyr_warning_frame_stack_prn_shared`, as described in
#' [stack_frames()].
#'
#' [stack_frames()] gives the warning `samplyr_warning_register_unverified`
#' on a register given with [exante_overlaps()] that it cannot check unit
#' by unit against the frame used by [execute()]: a register with reordered
#' rows or extra columns, because the frame digest records no unit keys, or
#' a component whose sample has no usable frame digest.
#'
#' [as_svydesign()] gives the warning `samplyr_warning_lonely_psu`, with the
#' fields `stage`, `n_strata` and, in phase 2, `phase`, for a stratum with a
#' single sampled unit not selected with certainty, the case that the option
#' `survey.lonely.psu` controls. Under the default `"fail"` of that option,
#' survey stops with an error when a standard error is requested.
#' [variance_estimators()] reports the same class for these strata.
#'
#' [as_svrepdesign()] gives the warning
#' `samplyr_warning_replicate_argument_ignored` on `replicates` under a
#' jackknife type, and on `fay.rho` under a jackknife or bootstrap type, which
#' do not use them.
#'
#' For a finalized reserve whose primary units were drawn with a spatial
#' method or a bounded cube, [as_svydesign()] and [as_svrepdesign()] give the
#' warning `samplyr_warning_reserve_approximation`, with the fields `stage`
#' and `method`. The variance treats those units as drawn with replacement,
#' so it can be much too large for an outcome related to the spatial or
#' bounded variables.
#'
#' @name execution_conditions
#' @family execution
#' @seealso [execute()], which raises them, [frame_summary()], whose
#'   `capped` column reports capping, [validate_frame()] to detect problems
#'   of a frame before execution.
NULL

#' Select units from a frame
#'
#' `execute()` selects units from one or more frames under a sampling design,
#' and returns a `tbl_sample` with the selected rows, their weights and the
#' design. With a `sampling_design` as first argument, `execute()` draws a new
#' sample. With a partially executed `tbl_sample`, it continues the remaining
#' stages of the sample's design. To start a new phase, pass a new design
#' first and the earlier sample as its frame.
#'
#' @param .data A `sampling_design` to start a new sample, or a partially
#'   executed `tbl_sample` to continue the remaining stages of its design.
#' @param ... Frames to select from: one data frame for a single stage or for
#'   a hierarchy that covers every stage, or one data frame per stage in stage
#'   order. A single unnamed list of data frames is the same call. With a new
#'   `sampling_design` as `.data`, a `tbl_sample` passed here is the frame of
#'   a new phase. Frames are matched by position. See [frame_input_grammar]
#'   for the forms, the reserved column names and which columns are copied to
#'   the next register.
#' @param stages Stages to execute, as an integer vector, or `NULL` (default)
#'   for every remaining stage. The stages must be consecutive. From a
#'   `sampling_design` they start at stage 1, and from a partial `tbl_sample`
#'   at its next stage.
#' @param seed Random seed, an integer between `-.Machine$integer.max` and
#'   `.Machine$integer.max`. With a given seed, the random number stream of
#'   the session is left unchanged. With `seed = NULL` (default), the random
#'   numbers of a draw are taken from the session stream, which is advanced,
#'   and [replay_design()] cannot reproduce the sample. No random numbers are
#'   used for a stage drawn on permanent random numbers, or in the calls that
#'   return stored occasions, finalize a reserve or record the units not
#'   fielded.
#'
#'   Use a different seed for each call on the same sample. A continuation or
#'   a new phase run with a seed used by an earlier call of its sample restarts
#'   the same stream, so the two selections are not independent, and
#'   `execute()` stops with an error when both calls draw at random. See
#'   [execution_conditions] for the scope of this check.
#' @param panels Panels (rotation groups) to divide the sample into: a number
#'   of panels, a rotation schedule, or an `svyplan_schedule` from
#'   [svyplan::design_schedule()]. A schedule is a data frame with integer
#'   `panel` and `period` columns, and optional `subround`, `active` and
#'   `visit` columns. Use [subrounds()] to divide one period into subrounds,
#'   with each unit visited once. The sample gains a `.panel` column. `NULL`
#'   (default) assigns no panels. `panels` cannot be combined with `reps`, or
#'   given again for a sample that already has panels. See [panel_assignment].
#' @param panel_stage Stage whose selected units are assigned to panels, or
#'   `NULL` (default) for the first stage executed. Used only with `panels`.
#'   The call must complete this stage, and it cannot be the stage with
#'   `reserve` in [draw()]. Units of later stages have the panel of their
#'   ancestor. With panels assigned below stage 1, units rotate within parent
#'   units that remain in the survey, which can bias estimates over time
#'   ([panel_assignment]).
#' @param small_pool What happens when a rotation schedule would leave a pool
#'   with no unit to activate at an occasion. `"error"` (default) stops with
#'   an error, and `NULL` uses `"error"`. `"permanent"` activates those units at
#'   every occasion, with a warning. Used only with a schedule
#'   ([panel_assignment]).
#' @param period,subround Occasions of a sample drawn with a schedule or with
#'   [subrounds()], or `NULL` (default). An occasion is one
#'   `(period, subround)` pair of the schedule, and `period` alone selects
#'   whole periods. With both, the values are paired position by position,
#'   with lengths equal or 1, so `period = 3, subround = 1:2` is the first two
#'   subrounds of period 3. Use `expand.grid()` for a cross. `subround`
#'   requires `period`, and each pair must exist in the schedule and appear
#'   once.
#'   - Without a frame, `execute(master, period = p)` returns the units of the
#'     panels active at those occasions, with the activation factor in
#'     `.weight`, and uses no random numbers. Several occasions are returned
#'     as one sample with `.period` and `.subround` columns. No other argument
#'     is accepted.
#'   - With a frame, `execute(master, listing, period = p, subround = s)` draws
#'     the remaining stages of the master for the units of that occasion and
#'     returns the master. It accepts one occasion, and `seed` and `stages`
#'     among the other arguments.
#'
#'   See [panel_assignment] for the weights of an occasion and the calls that
#'   draw the later stages occasion by occasion.
#' @param response_status A column of the sample with the final disposition of
#'   each listed unit, in the terms of the AAPOR Standard Definitions: whether
#'   the unit was eligible and whether it responded.
#'   `execute(sample, response_status = col)` finalizes the stage with
#'   `reserve` in [draw()] using these fieldwork outcomes, and accepts no
#'   other argument. The column contains AAPOR codes, read by their leading
#'   digit, or the words `"interview"`, `"noninterview"`, `"unknown"` and
#'   `"ineligible"`, with `NA` for a reserve unit that was not released.
#'   Every unit of the main sample must have a code ([reserve_lists]). At a
#'   stage without a reserve, above the last stage, `execute()` records instead
#'   which units could not be fielded, with `unit_size`, and the weights are
#'   unchanged ([units_not_fielded]).
#' @param unit_size A column of the sample with the number of final units in
#'   each unit recorded by `response_status`, such as the households of an
#'   EA. It is required when a stage without a reserve is recorded, and is
#'   used to weight the units not fielded in the export.
#' @param reps Number of independent replicate samples to draw, at least 2, or
#'   `NULL` (default) for one sample. The replicates are stacked in one
#'   `tbl_sample` with a `.replicate` column, from 1 to `reps`. Their seeds are
#'   drawn from `seed`, because consecutive seeds do not give independent
#'   draws in R, and are stored in `attr(sample, "metadata")$replicate_seeds`,
#'   so replicate `r` alone is `execute(design, frame, seed = replicate_seeds[r])`.
#'
#'   `reps` cannot be combined with `panels` or with stages drawn on permanent
#'   random numbers. When a replicated sample is continued or used as the
#'   frame of a new phase, the stages are drawn for each replicate, and they
#'   cannot use permanent random numbers either. To continue one replicate, or
#'   to use it as the frame of a new phase, first keep the complete replicate
#'   with `dplyr::filter(sample, .replicate == r)`.
#'   `as_svrepdesign(type = "random_groups")` estimates the variance from the
#'   variation between replicates, for any selection method.
#' @param frame_digest The frame digest recorded with the sample and read by
#'   [frame_summary()]: a record of the selection pools, their inclusion
#'   probabilities or expected numbers of hits, and the selected units. The
#'   digest has no effect on selection, weights or estimation.
#'   - `"summary"` (default): exact values for cluster stages, and constant or
#'     quantile-compressed values for element stages.
#'   - `"full"`: exact values for every unit of every stage.
#'   - `"none"`: no digest. Use it for repeated executions such as a
#'     simulation loop, because `"summary"` reduces storage but not time.
#'
#'   The digest contains the identifiers of the selected units, even under
#'   `"summary"`, so treat the sample and a saved design file as confidential.
#'   See [frame_summary()] for the content of a digest at later stages, in a
#'   continuation and with replicates.
#'
#' @return A `tbl_sample`: a data frame of the selected rows. When a method can
#'   select a unit more than once, the rows of the unit are repeated for each
#'   hit, so a cluster selected twice has two copies of its rows. `.draw_k`
#'   distinguishes repeated selections of the same unit at stage `k`. A partial
#'   sample contains the rows of a cluster once for each hit, and different
#'   rows can be selected for each hit at a later stage.
#'
#'   The generated columns are `.sample_id`, `.stage`, `.weight`, and
#'   `.weight_k` and `.fpc_k` for each stage `k`, with `.draw_k` at a stage
#'   that can select a unit more than once and `.certainty_k` at an
#'   unequal-probability or balanced stage. `.weight` is the product of the
#'   stage weights, and of the phase weights in a multi-phase sample.
#'   [sample_columns] lists every generated column, including those added by
#'   `reserve`, `reps`, `panels`, a new phase and an occasion.
#'
#'   `nrow()` counts rows, not the units selected at each stage: a sample of
#'   two clusters with two rows each has 4 rows. After a partial execution on
#'   one frame, the sample contains every row under the selected units.
#'   `execute(master, listing, period = , subround = )` returns the master,
#'   and `execute(program, period = )` on a [rotation_program()] returns a
#'   `rotation_occasion`.
#'
#' @details
#' # Forms of a call
#'
#' The operation depends on the first argument, on whether a frame is given,
#' and on arguments such as `reps` or `response_status`.
#'
#' - `execute(design, frame)` draws a new sample.
#' - `execute(design, frame, stages = 1)` stops after stage 1, before the
#'   last stage.
#' - `execute(partial, listing)` continues the remaining stages.
#' - `execute(design2, sample1)` starts a new phase from an earlier sample.
#' - `execute(design, frame, reps = 10)` draws independent replicates.
#' - `execute(design, frame, panels = schedule)` draws a master sample and
#'   assigns panels.
#' - `execute(master, listing, period = 2)` draws the later stages of one
#'   occasion.
#' - `execute(master, period = 2)` returns stored occasions.
#' - `execute(program, period = 2)` returns an occasion of a
#'   [rotation_program()].
#' - `execute(listed, response_status = col)` finalizes a reserve with
#'   fieldwork outcomes ([reserve_lists]).
#' - `execute(partial, response_status = col, unit_size = size)` records the
#'   units not fielded ([units_not_fielded]).
#'
#' With a `tbl_sample` in first position, `execute()` continues the sample's
#' design. With a `tbl_sample` passed as the frame, it starts a new phase.
#'
#' # Multi-stage frames
#'
#' A single frame for all stages must contain the clustering variables of
#' every stage, and the identifiers of a lower stage can repeat across parent
#' units. With one frame per stage, each register must contain the identifier
#' of its units and the identifiers of the stages above, which link its
#' rows to the units selected there. Each register is restricted to the units
#' selected at the stage above, and the columns of those units are copied
#' onto it.
#' Before any stage is drawn, every later stage is checked on all the units it
#' could reach, as [validate_frame()] does. See [frame_input_grammar] for the
#' rules.
#'
#' # Partial execution and continuation
#'
#' Use `stages` to stop before the last stage. `execute()` then returns a
#' partial `tbl_sample`. The frame of the next stage, such as a listing of
#' households in the selected EAs, is produced in the field, and
#' `execute(partial, listing)` continues the same design. To keep a partial sample small, draw stage 1 from a register with
#' one row per unit of that stage, and pass the frame of the next stage when
#' the design continues. See [frame_input_grammar] for how a continuation
#' reads its frame and when it requires `stages`.
#'
#' # Multi-phase sampling
#'
#' `execute(new_design, previous_sample)` selects a new phase from an earlier
#' sample. Weights are multiplied across phases. [as_svydesign()] uses
#' [survey::twophase()] for supported two-phase samples, and its example of a
#' subsample within pools shows when two selections are exported as one
#' phase. A third phase cannot be exported. A later stage of the new phase can
#' be drawn from a separate listing, as in
#' `execute(new_design, previous_sample, listing)`. A listed row then has the
#' previous-phase weight of the unit it is listed under, so the rows of
#' that unit must have one previous-phase weight. Otherwise, draw that stage
#' from the previous sample instead.
#'
#' # When a design cannot be realized as written
#'
#' For a fixed-size draw without replacement, `on_capped = "warn"` in [draw()]
#' selects the whole pool if it has fewer units than requested. The weights
#' can then differ across pools, some sampled and others selected in full.
#' `execute()` reports this outcome and four related ones as classed
#' conditions with a `payload`. With the default digest, capping is also
#' reported after selection in the `capped` column of
#' `frame_summary(sample, detail = "pool")`.
#' See [execution_conditions] for the five classes and their fields.
#'
#' @examples
#' ## Stratified sample with proportional allocation
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 5789)
#' table(sample$region)
#' summary(sample$.weight)
#'
#' ## Two stages with one frame per stage
#' # Frames are matched to stages by position: districts first, then EAs.
#' districts <- dplyr::distinct(zwe_eas, province, district)
#' two_stage <- sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 8) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 3)
#' sample <- execute(two_stage, districts, zwe_eas, seed = 424)
#' length(unique(sample$district))
#' nrow(sample)
#'
#' # The same call with the frames in a list
#' same <- execute(two_stage, list(districts, zwe_eas), seed = 424)
#' identical(sample$ea_id, same$ea_id)
#'
#' ## Stage 1 now, stage 2 after listing
#' design <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 5, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 12)
#' selected_eas <- execute(design, bfa_eas, stages = 1, seed = 2)
#' nrow(selected_eas)
#'
#' # The listing of households in the selected EAs is the next frame.
#' listing <- selected_eas |>
#'   as.data.frame() |>
#'   dplyr::reframe(hh_id = seq_len(20), .by = ea_id)
#' sample <- execute(selected_eas, listing, seed = 43)
#' nrow(sample)
#'
#' ## A second phase drawn from the first
#' phase1 <- sampling_design() |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 42)
#' phase2 <- sampling_design() |>
#'   draw(n = 50) |>
#'   execute(phase1, seed = 123)
#' range(phase2$.weight)
#'
#' ## Independent replicates
#' replicated <- sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 42, reps = 5)
#' table(replicated$.replicate)
#'
#' ## Subrounds, with households drawn one subround at a time
#' monthly <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 12, method = "pps_systematic", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 5) |>
#'   execute(bfa_eas, stages = 1, seed = 1, panels = subrounds(12))
#' # The EAs of month 3 are listed, and their households are drawn.
#' month_3 <- dplyr::filter(as.data.frame(monthly), .panel == 3)
#' listing_3 <- dplyr::reframe(month_3, hh_id = seq_len(20), .by = ea_id)
#' monthly <- execute(monthly, listing_3, period = 1, subround = 3, seed = 103)
#' nrow(execute(monthly, period = 1, subround = 3))
#'
#' @seealso
#' [sampling_design()] and [draw()] to specify a design, [frame_input_grammar]
#' for the frames, [sample_columns] for the generated columns,
#' [execution_conditions] for the conditions `execute()` raises,
#' [frame_summary()] for the frame digest.
#'
#' @family execution
#' @export
execute <- function(
  .data,
  ...,
  stages = NULL,
  seed = NULL,
  panels = NULL,
  panel_stage = NULL,
  small_pool = NULL,
  reps = NULL,
  period = NULL,
  subround = NULL,
  response_status = NULL,
  unit_size = NULL,
  frame_digest = c("summary", "full", "none")
) {
  local_key_loc_cache()
  response_status <- rlang::enquo(response_status)
  unit_size <- rlang::enquo(unit_size)
  # Read this before `match.arg()` fills its default.
  frame_digest_given <- !missing(frame_digest)
  frame_digest <- with_error_class(
    rlang::arg_match(frame_digest),
    "samplyr_error_execute_argument"
  )

  # Read call names without evaluating stray arguments.
  check_execute_dot_names(enquos(...))
  dots <- list(...)
  occasion <- occasion_request(period, subround)

  if (is.data.frame(.data) && !is_tbl_sample(.data)) {
    abort_frame_misplaced(
      "execute",
      design_given = any(vapply(dots, is_sampling_design, logical(1)))
    )
  }

  if (quo_is_null(response_status) && !quo_is_null(unit_size)) {
    abort_samplyr(
      c(
        "{.arg unit_size} requires {.arg response_status}.",
        "i" = "{.arg unit_size} gives the size of the units not fielded at a
               stage recorded with {.arg response_status}."
      ),
      class = "samplyr_error_execute_argument"
    )
  }
  # The codes of units already drawn are read to finalize or record.
  if (!quo_is_null(response_status)) {
    return(settle_reserve(
      .data,
      response_status,
      unit_size = unit_size,
      frames = dots,
      stages = stages,
      seed = seed,
      panels = panels,
      panel_stage = panel_stage,
      small_pool = small_pool,
      reps = reps,
      occasion = occasion,
      frame_digest_given = frame_digest_given
    ))
  }

  if (is_tbl_sample(.data)) {
    check_recorded_next(.data, panels = panels)
  }

  execution_environment <- capture_execution_environment()

  # Only an occasion can be built from a program.
  if (is_rotation_program(.data)) {
    if (is_null(occasion)) {
      abort_samplyr(
        c(
          "A rotation program is executed one occasion at a time.",
          "i" = "{.code execute(program, period = p, subround = s)} returns one
                 occasion."
        ),
        class = "samplyr_error_program_occasion_required"
      )
    }
    return(materialize_program_occasion(
      .data,
      occasion,
      frames = dots,
      stages = stages,
      seed = seed,
      panels = panels,
      panel_stage = panel_stage,
      small_pool = small_pool,
      reps = reps,
      frame_digest_given = frame_digest_given,
      execution_environment = execution_environment
    ))
  }

  # With an occasion, the listing is used to draw that occasion's later stages.
  if (
    !is_null(occasion) &&
      length(dots) > 0L &&
      is_tbl_sample(.data) &&
      length(remaining_stages(.data)) > 0L
  ) {
    return(draw_occasion(
      .data,
      occasion,
      frames = dots,
      stages = stages,
      seed = seed,
      panels = panels,
      panel_stage = panel_stage,
      small_pool = small_pool,
      reps = reps,
      frame_digest_given = frame_digest_given
    ))
  }

  # Build occasions before frame normalization.
  if (!is_null(occasion)) {
    return(materialize_occasion(
      .data,
      occasion,
      frames = dots,
      stages = stages,
      seed = seed,
      panels = panels,
      panel_stage = panel_stage,
      small_pool = small_pool,
      reps = reps,
      frame_digest_given = frame_digest_given,
      execution_environment = execution_environment
    ))
  }

  supplied <- normalize_execute_frames(dots)
  frames <- supplied$frames

  if (length(frames) == 0) {
    abort_samplyr(
      "At least one frame must be supplied.",
      class = "samplyr_error_frame_count"
    )
  }

  check_execute_dots(frames, collected = supplied$collected)
  for (i in seq_along(frames)) {
    frames[[i]] <- prepare_frame(frames[[i]])
  }

  # Use the same preflight as `validate_frame()`.
  check_frames_executable(
    frames,
    labels = if (supplied$collected) names(frames) else NULL,
    allow_generated = is_tbl_sample(.data),
    allow_stripped = !is_sampling_design(.data),
    require_rows = FALSE
  )

  if (!is_null(seed)) {
    if (
      length(seed) != 1L ||
        !is_integerish_numeric(seed) ||
        seed < -.Machine$integer.max ||
        seed > .Machine$integer.max
    ) {
      abort_samplyr(
        "{.arg seed} must be a single integer between
         { -.Machine$integer.max } and { .Machine$integer.max }.",
        class = "samplyr_error_seed_range"
      )
    }
    seed <- as.integer(round(seed))
  }

  panels <- normalize_panel_input(
    panels,
    panel_stage = panel_stage,
    small_pool = small_pool
  )

  if (!is_null(reps)) {
    if (
      !is.numeric(reps) ||
        length(reps) != 1 ||
        !is_integerish_numeric(reps) ||
        reps < 2
    ) {
      abort_samplyr(
        "{.arg reps} must be a single whole number of at least 2.",
        class = "samplyr_error_execute_argument"
      )
    }
    reps <- as.integer(round(reps))
  }

  if (!is_null(reps) && !is_null(panels)) {
    abort_samplyr(
      "{.arg panels} and {.arg reps} cannot be used together.",
      class = "samplyr_error_execute_argument"
    )
  }

  if (is_sampling_design(.data)) {
    design <- .data
    executed <- NULL
    validate_design_complete(design)
  } else if (is_tbl_sample(.data)) {
    check_weight_contract_execute(.data, "execute")
    check_no_occasion_draws(.data)
    design <- get_design(.data)
    executed <- get_stages_executed(.data)
  } else {
    abort_samplyr(
      "{.arg .data} must be a {.cls sampling_design} or a {.cls tbl_sample}.",
      class = "samplyr_error_design_expected"
    )
  }

  # Resolve frames before consuming RNG state.
  schedule <- stage_frame_schedule(design, frames, stages, executed)
  schedule <- schedule_unit_columns(schedule, design)
  design <- resolve_cluster_nesting(
    design,
    schedule$entries,
    previous_sample = if (is_tbl_sample(.data)) as.data.frame(.data)
  )
  if (is_sampling_design(.data)) {
    .data <- design
  } else {
    attr(.data, "design") <- design
  }

  # Before any RNG, so deserialized designs are covered too.
  validate_certainty_bridge(design, schedule)
  check_reserve_order(
    design,
    schedule$stages,
    sample = if (is_tbl_sample(.data)) .data
  )

  # A deserialized design never ran the draw() validators.
  check_custom_methods_match_record(design, strict = FALSE)

  # Resolve panel stages before consuming RNG state.
  panels <- resolve_panel_stage(
    panels,
    executed = sort(unique(c(executed, schedule$stages))),
    design = design
  )

  # Compare adjacent frame populations once.
  warn_incomplete_registers(
    schedule,
    design,
    previous_sample = if (is_tbl_sample(.data)) as.data.frame(.data) else NULL
  )

  # Every reachable unit, so acceptance does not depend on the seed.
  preflight_later_stages(
    schedule,
    design,
    sample = if (is_tbl_sample(.data)) .data else NULL
  )
  for (entry in schedule$entries) {
    check_variance_strata(design, entry$stage, entry$frame)
  }

  # Keep panel diagnostics at the execute() call.
  user_call <- current_env()

  run_execution <- function() {
    rlang::local_error_call(caller_env())
    warn_if_modified <- function(obj, role) {
      status <- sample_realization_status(obj)
      same_partial_design <-
        identical(role, "frame") &&
        is_sampling_design(.data) &&
        identical(declared_design(get_design(obj)), declared_design(.data)) &&
        length(get_stages_executed(obj)) < length(.data$stages)

      stage_hint <- if (same_partial_design) {
        c(
          "i" = "Passing a partial result as a frame starts a new sampling
                 phase and restarts the design at stage 1. It does not
                 continue with only the remaining stages.",
          "i" = "For operational multi-stage sampling, continue from the
                 unmodified partial sample and pass the listing as its frame:
                 {.code partial_sample |> execute(listing_frame)}."
        )
      } else {
        character(0)
      }

      if (same_partial_design && status$ok) {
        warn_samplyr(
          c(
            "The sample passed as the frame is a partial result of the same
             design.",
            stage_hint,
            "i" = "A new phase is a valid call. {.fn as_svydesign} exports a
                   sample of up to two phases."
          ),
          class = "samplyr_warning_same_design_frame"
        )
      }

      if (!status$ok) {
        mods <- union(status$mods, status$inherited)
        warn_samplyr(
          c(
            "The {role} sample was modified after execution ({.field {mods}} changed).",
            "i" = "Its weights and design metadata are used as they are for the
                   new selection.",
            if (identical(role, "input")) {
              c(
                "i" = "The continued sample is marked as modified too, so {.fn
                       as_svydesign} and {.fn as_svrepdesign} cannot export it."
              )
            } else {
              c(
                "i" = "{.fn as_svydesign} and {.fn as_svrepdesign} cannot
                       export the new phase, except as random groups of
                       replicates. To subsample some units, draw from the
                       sample as executed, with the screening variable as a
                       stratum, then subset the exported design."
              )
            },
            stage_hint,
            "i" = "If rows were removed to define a subpopulation, restrict the
                   frame before execution instead."
          ),
          class = "samplyr_warning_modified_sample"
        )
      }
    }
    # Empty replicates otherwise disappear from the stacked sample.
    if (is_tbl_sample(.data)) {
      check_replicate_ids(.data, "input")
      warn_if_modified(.data, "input")
      check_no_empty_replicates(.data, blocked = "stages")
    } else {
      # Prior-phase sample frames retain provenance. Listing frames do not.
      for (f in frames) {
        if (is_tbl_sample(f)) {
          check_replicate_ids(f, "frame")
          warn_if_modified(f, "frame")
          check_no_empty_replicates(f, blocked = "phase")
        }
      }
    }

    # Detect replicated samples used as phase frames.
    frame_has_reps <- any(vapply(
      frames,
      function(f) {
        is_tbl_sample(f) && has_multiple_replicates(f)
      },
      logical(1)
    ))
    inherits_reps <- frame_has_reps ||
      (is_tbl_sample(.data) && has_multiple_replicates(.data))

    # Check PRN conflicts only for stages executed now.
    if (!is_null(reps) || inherits_reps) {
      valid_stages <- schedule$stages
      if (length(valid_stages) > 0) {
        has_prn <- any(vapply(
          valid_stages,
          function(idx) {
            !is_null(design$stages[[idx]]$draw_spec$prn)
          },
          logical(1)
        ))
        if (has_prn && !is_null(reps)) {
          abort_samplyr(
            c(
              "{.arg reps} cannot be used when an executed stage uses permanent random numbers.",
              "i" = "With the same permanent random numbers in every replicate,
                     the selections would be dependent across replicates.",
              "i" = "For repeated samples on permanent random numbers, call
                     {.fn execute} once for each PRN column."
            ),
            class = "samplyr_error_execute_argument"
          )
        }
        if (has_prn) {
          abort_samplyr(
            c(
              "A stage drawn on permanent random numbers cannot be executed on
               a replicated sample.",
              "i" = "Where replicates share a pool, the same units would be
                     selected in each replicate, so the replicates would not be
                     independent.",
              "i" = "Execute the stage on each replicate with its own PRN
                     column, or remove {.arg prn} from the stage's {.fn draw}."
            ),
            class = "samplyr_error_replicated_sample_unsupported"
          )
        }
      }
    }

    if (is_sampling_design(.data)) {
      if (frame_has_reps) {
        if (!is_null(reps)) {
          abort_samplyr(
            c(
              "{.arg reps} cannot be used with a replicated frame.",
              "i" = "The frame has {n_replicates(frames[[1]])} replicates, and
                     the new phase is drawn for each of them."
            ),
            class = "samplyr_error_replicated_sample_unsupported"
          )
        }
        if (!is_null(panels)) {
          abort_samplyr(
            "{.arg panels} cannot be used with a replicated frame.",
            class = "samplyr_error_replicated_sample_unsupported"
          )
        }
        execute_replicated_multiphase(
          .data,
          schedule,
          seed,
          execution_environment
        )
      } else if (is_null(reps)) {
        execute_design(
          .data,
          schedule,
          seed,
          panels,
          execution_environment,
          frame_digest = frame_digest,
          call = user_call
        )
      } else {
        execute_replicated(
          .data,
          schedule,
          seed,
          reps,
          executor = "design",
          execution_environment = execution_environment,
          frame_digest = frame_digest
        )
      }
    } else {
      has_existing_reps <- has_multiple_replicates(.data)
      if (has_existing_reps && !is_null(reps)) {
        abort_samplyr(
          c(
            "{.arg reps} cannot be used with a replicated sample.",
            "i" = "The sample has {n_replicates(.data)} replicates, and the
                   remaining stages are drawn for each of them."
          ),
          class = "samplyr_error_replicated_sample_unsupported"
        )
      }
      if (has_existing_reps) {
        execute_replicated_continuation(
          .data,
          schedule,
          seed,
          panels,
          execution_environment,
          frame_digest = frame_digest,
          call = user_call
        )
      } else if (!is_null(reps)) {
        execute_replicated(
          .data,
          schedule,
          seed,
          reps,
          executor = "continuation",
          execution_environment = execution_environment
        )
      } else {
        execute_continuation(
          .data,
          schedule,
          seed,
          panels,
          execution_environment,
          frame_digest = frame_digest,
          call = user_call
        )
      }
    }
  }

  # A call without a seed records whether it read the random stream.
  stream_before <- if (is_null(seed)) random_stream_state()
  # Emit one report per execution.
  result <- report_selection_events(
    if (!is_null(seed) && is_null(reps)) {
      withr::with_seed(seed, run_execution())
    } else {
      run_execution()
    },
    later_phase = is_sampling_design(.data) &&
      any(vapply(frames, is_tbl_sample, logical(1)))
  )
  if (is_tbl_sample(result) && is_null(reps)) {
    attr(result, "metadata")$random_stream <- if (is_null(seed)) {
      !identical(stream_before, random_stream_state())
    }
  }
  abort_reused_stage_seed(
    result,
    seed,
    linked = c(list(.data), frames),
    stages = schedule$stages,
    call = user_call
  )
  result
}

#' The state of the R random stream, `NULL` before it was first used
#' @noRd
random_stream_state <- function() {
  get0(".Random.seed", envir = globalenv(), inherits = FALSE)
}

#' The named arguments of execute(), which a misspelled one is matched to
#' @noRd
execute_argument_names <- function() {
  setdiff(names(formals(execute)), c(".data", "..."))
}

#' Report a stray argument passed in execute()'s dots as a frame
#'
#' `stages`, `seed`, `panels`, `reps` and `frame_digest` all follow `...`, so
#' R matches them exactly and a misspelled name is passed here as an extra
#' frame. The error names the stray argument rather than its position, which
#' would describe the wrong problem.
#'
#' This reads the call's own argument names, so it runs before the frames are
#' normalized: inside a list, a name is a frame label and must never be read
#' as a misspelled argument.
#' @noRd
check_execute_dot_names <- function(dots, call = rlang::caller_env()) {
  reserved <- execute_argument_names()
  nms <- names(dots) %||% rep("", length(dots))

  for (i in seq_along(dots)) {
    name <- nms[[i]]
    if (identical(name, "wave")) {
      abort_samplyr(
        c(
          "An occasion is given by {.arg period} and an optional {.arg
           subround}.",
          "x" = "{.arg wave} is not an argument of {.fn execute}.",
          "i" = "Use {.code execute(master, period = p)} for a whole period, or
                 {.code execute(master, period = p, subround = s)} for one
                 occasion."
        ),
        class = "samplyr_error_unknown_argument",
        call = call
      )
    }
    if (!nzchar(name) || is.null(suggest_reserved_arg(name, reserved))) {
      next
    }
    abort_samplyr(
      c(
        "{.fn execute} received an unexpected argument.",
        stray_arg_bullets(name, reserved),
        "i" = "Frames are passed positionally, in stage order."
      ),
      class = "samplyr_error_unknown_argument",
      call = call
    )
  }
  invisible(dots)
}

#' Resolve the two spellings of execute()'s frames into one ordered list
#'
#' Frames are normally written out one per argument. A single unnamed list
#' collects the same frames as a value, which is what a caller building them
#' programmatically has: `replay_design()` and any loop over registers would
#' otherwise have to splice. Data frames are lists too, so the data-frame test
#' comes first, and a named list stays an ordinary argument so a misspelled
#' one is still reported as such.
#' @noRd
normalize_execute_frames <- function(dots, call = rlang::caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))
  is_bare_list <- function(x) !is.data.frame(x) && is.list(x)

  collections <- which(vapply(dots, is_bare_list, logical(1)) & !nzchar(nms))
  if (length(collections) == 0) {
    return(list(frames = dots, collected = FALSE))
  }
  if (length(collections) == 1L && length(dots) == 1L) {
    return(list(frames = dots[[1]], collected = TRUE))
  }

  # Plain text keeps the two pluralized counts separate.
  where <- paste(collections, collapse = ", ")
  detail <- paste0(
    if (length(collections) == 1L) "Argument " else "Arguments ",
    where,
    if (length(collections) == 1L) " is a list" else " are lists",
    ", alongside ",
    length(dots) - length(collections),
    if (length(dots) - length(collections) == 1L) {
      " other argument."
    } else {
      " other arguments."
    }
  )
  abort_samplyr(
    c(
      "{.fn execute} received both a list of frames and separate frames.",
      "x" = detail,
      "i" = "Pass every frame as its own argument, or all of them as one
             list."
    ),
    class = "samplyr_error_frame_count",
    call = call
  )
}

#' Check the frames execute() will sample from
#'
#' `collected` gives the source of the frames, which determines what a name
#' means. On the call's own arguments a name can be a misspelled argument,
#' so it is diagnosed as one. Inside a list it is a frame label, as
#' documented, and an invalid member is an invalid frame rather than a stray
#' argument.
#' @noRd
check_execute_dots <- function(
  frames,
  collected = FALSE,
  call = rlang::caller_env()
) {
  reserved <- execute_argument_names()
  nms <- names(frames) %||% rep("", length(frames))

  for (i in seq_along(frames)) {
    name <- nms[[i]]
    if (is.data.frame(frames[[i]])) {
      next
    }
    stray <- nzchar(name) && !collected

    abort_samplyr(
      c(
        if (stray) {
          c(
            "{.fn execute} received an unexpected argument.",
            stray_arg_bullets(name, reserved)
          )
        } else if (collected) {
          c(
            "{frame_token(i, name)} must be a data frame.",
            "x" = "Got {.cls {class(frames[[i]])[[1]]}}."
          )
        } else {
          c(
            "Argument {i} to {.fn execute} must be a data frame.",
            "x" = "Got {.cls {class(frames[[i]])[[1]]}}."
          )
        },
        "i" = "Frames are passed positionally, in stage order."
      ),
      class = if (stray) {
        "samplyr_error_unknown_argument"
      } else {
        "samplyr_error_frame_not_data_frame"
      },
      call = call
    )
  }

  invisible(frames)
}
