#' Conditions raised during execution
#'
#' [execute()] signals five conditions when a *selection* cannot be realized
#' as written, because a pool held fewer units than the stage asked for. Each
#' is a classed condition carrying a `payload`, so it can be caught and
#' inspected rather than only read. They are reported once per stage per
#' distinct finding, not once per capped pool and not once per replicate.

#'
#' A pool holding fewer units than the stage asks for is selected whole, which
#' makes the design non-self-weighting. `execute()` reports this once per
#' stage for each distinct finding, however many pools capped, however many
#' parent pools the stage ran inside, and however many replicates ran. Which
#' condition you get depends on what happened, not on which part of the
#' package noticed:
#'
#' \describe{
#'   \item{`samplyr_warning_size_capped`}{Some pools ran short. The stage left
#'     units behind in the pools it did not exhaust. A stage that sets
#'     `on_capped = "error"` in [draw()] refuses instead, before anything is
#'     drawn, with `samplyr_error_size_capped` and the same `stage` and
#'     `payload` fields, counted over the candidate pools.}
#'   \item{`samplyr_warning_census`}{The stage selected every unit available
#'     in the pools it executed, so it contributes no sampling variance. This
#'     is a claim about the stage: above the first stage those pools are the
#'     ones a sampled ancestor supplied, and the design as a whole is a census
#'     only if every stage is. It is raised when a take exceeded a pool, and
#'     also when none did but every pool was taken whole anyway: a fraction
#'     below 1 that rounding or `min_n` raised to every pool's size, or a
#'     stage below the first whose pools each hold one unit, as when units an
#'     earlier stage selected are subsampled as a new stage instead of a
#'     second phase. Its payload then carries `cause`, one of `"frac"`,
#'     `"min_n"` or `"single_unit"`. A take equal to every pool's size, or
#'     `frac = 1`, asks for the census and is not reported.}
#'   \item{`samplyr_warning_nominal_cap`}{A random-size method asked for more
#'     units than the pool holds. Clamping every chance at one caps the target
#'     the stage aims at. It does not select that many units, and the realized
#'     size usually lands below the cap.}
#'   \item{`samplyr_warning_poisson_shortfall`}{A `pps_poisson` pool resolved
#'     to an expectation more than 5% below what it could have reached,
#'     because dominant units saturated at probability 1. Measured against the
#'     reachable target, so a pool whose target the population already reduced
#'     is charged only for the further reduction saturation caused. See
#'     [draw()].}
#'   \item{`samplyr_message_allocation_capped`}{A feasible allocation was
#'     redistributed past a saturated stratum. A message, not a warning:
#'     nothing went wrong, and simulation loops can silence it with
#'     `suppressMessages()`.}
#' }
#'
#' The `on_capped = "error"` check covers every pool the stage would draw from
#' if its parent were selected, so whether a design runs does not depend on the
#' seed. An allocation total above the population of the stage counts as capped.
#' A stratum an allocation method fills to its population and whose surplus goes
#' to other strata does not, because the total is delivered, and neither does a
#' `min_n` above the population with `frac`, which makes that stratum a census.
#' [execute()] checks a stage when it receives that stage's frame, so in staged
#' execution a later stage is checked by the call that lists it.
#' [validate_frame()] and [exante_expectation()] refuse the same designs,
#' while [frame_summary()] still reports their short pools.
#'
#' Six more are reported the same way, once per stage with a `payload`,
#' although nothing was capped. `samplyr_message_singleton_pool` names the
#' strata of a fixed-size design without replacement that draw a single unit
#' outside certainty. Such a stratum gives no variance estimate of its own:
#' survey stops on it, and the export warns
#' again. It is a message because one unit per stratum is sometimes the
#' design. Its payload carries `pool_keys` and `n_singleton`, the number of
#' such strata, each counted once in every parent it appears in. When the
#' sizes come from `stratify_by(alloc = )`, `n` is a total shared across the
#' strata, so a small stratum can receive one unit, and the message names
#' the method. Without `alloc`, `n` is taken in each stratum. `min_n` bounds
#' a stratum's whole take, certainty units included, and
#' `stratify_by(variance_strata = )` groups such strata for the variance.
#'
#' `samplyr_message_certainty_selected` names the pools where a fixed-size
#' PPS draw without replacement took units with certainty because their
#' share of the pool's size is above `1 / n` (see the certainty section of
#' [draw()]). It is a message, since such units are part of the design. A
#' stage that declares `certainty_size` or `certainty_prop` states its rule
#' and is not reported, and neither is a pool taken whole. Its payload
#' carries `pool_keys`, `n_certain`, the number of such units, and
#' `n_pools`.
#'
#' `samplyr_message_panel_certainty` comes from a panel count, `panels = k`,
#' that keeps certainty units in a pool of their own. Such units are active
#' at every occasion once a schedule rotates the panels, and the panel sizes of
#' their stratum can differ by two. The message points to [subrounds()] for a
#' partition visited once, such as fieldwork months. A schedule states
#' rotation and is not reported. Its payload carries `pool_keys`,
#' `n_certainty` and `n_pools`.
#'
#' `samplyr_message_absent_strata` names the strata that an explicit `n` (a
#' named vector or a data frame) gives a positive take but a selected parent
#' does not hold, such as a province with no urban EA under `n =
#' data.frame(urban_rural = c("Urban", "Rural"), n = c(2, 2))`. That parent's
#' take falls short of the table's total. It is a message, because a parent can
#' lack a category by design. Its payload carries `pool_keys`, each a parent and
#' the stratum it lacks, and `n_absent`, the number of such pairs. A stratum
#' missing from the whole stage is refused instead
#' (`samplyr_error_alloc_unknown_strata`).
#'
#' `samplyr_message_allocation` comes from [validate_frame()] when
#' `stratify_by(alloc = )` shares a total `n`. It gives the take of each
#' stratum, or their range when the stage has several parents, and says
#' when strata with equal remainders were served by larger target, then in
#' the order of their labels, which the `tied` column of
#' `frame_summary(design, frame, detail = "pool")` marks. Without `alloc`,
#' `n` would be taken in each stratum. Its payload carries `alloc`, `n`,
#' `n_parents`, `n_tied`, `pool_keys` and `sizes`.
#'
#' `samplyr_message_prn_repeated_parent` says that a stage draws on
#' permanent random numbers below a stage that can select a unit more than
#' once. A stage can when a pool takes two draws or more beyond its
#' certainty units, and under minimum replacement only when a unit is also
#' expected more than once. Every hit of such a unit then draws the same
#' subsample. The weights hold, but the hits are dependent, so the variance
#' exports and [joint_expectation()] refuse the sample
#' (`samplyr_error_prn_repeated_parent`), and the sample of a later phase
#' drawn from it. A later phase drawn on permanent random numbers is
#' refused the same way when the rows of two hits share their numbers. A
#' stage that takes every unit is not reported, and neither is a frame that
#' carries the hit number `.draw_k` of each such stage with numbers of each
#' hit's own. Its payload carries `stage`.
#'
#' A selected unit that has no rows in the next stage's frame is reported the
#' same way under that stage's `on_empty = "warn"` in [draw()]:
#' `samplyr_warning_empty_parent`, with `pool_keys` and `n_empty`. Under
#' `"warn"` or `"silent"` the unit stays in the design with nothing selected
#' under it and contributes zero to every total. It is recorded in the
#' sample, counted by [summary()], exempt from the incomplete-register checks
#' of [validate_frame()] and [execute()], and, under `"warn"`, named at export
#' by [as_svydesign()]. A primary unit left with no row is exported as zero
#' rows, which keep it in the variance, as [variance_estimation] describes.
#' Under `"error"` it is refused (`samplyr_error_frame_missing_parent`).
#'
#' A replicated execution with empty replicates cannot feed a later
#' [execute()] call (a new phase or a stage continuation). It raises
#' `samplyr_error_empty_phase_replicate` rather than skip them and condition
#' downstream results on nonempty realizations. Handle them explicitly, for
#' example by executing each nonempty replicate separately and accounting
#' for the empty ones in the analysis.
#'
#' These are not every condition `execute()` raises. Panel assignment has one
#' of its own, `samplyr_warning_panel_small_pool`, documented with
#' `small_pool`: it is about a pool too small to *rotate* rather than too
#' small to draw from, fires once for the assignment rather than per stage,
#' and carries no `payload`.
#'
#' Every condition carries `stage`, an `operation` naming the detected event,
#' and a `payload` of aggregated detail. Payload fields mean the same thing
#' wherever the event was detected:
#'
#' \describe{
#'   \item{`pool_keys`}{The pools affected, qualified by their parent, so a
#'     stratum capping inside three clusters reports three pools rather than
#'     one.}
#'   \item{`n_capped`, `n_pools`}{Pools affected, out of pools executed.}
#'   \item{`n_requested`}{Units the stage asked for.}
#'   \item{`n_actual`}{Units selected.}
#'   \item{`n_available`}{Units the stage could have reached.}
#'   \item{`n_reachable`}{The target after any population bound, which is what
#'     a `pps_poisson` shortfall is measured against.}
#'   \item{`n_expected`}{The resolved expectation of a random-size stage.}
#'   \item{`n_clipped`}{Units whose computed chance exceeded one. Units taken
#'     by an explicit `certainty_size`/`certainty_prop` rule sit at one by
#'     instruction and are not counted here.}
#'   \item{`n_moved`}{Units redistributed by an allocation method.}
#'   \item{`n_absent`}{Parent and stratum pairs an explicit `n` names that
#'     the frame does not hold.}
#'   \item{`n_replicates`, `varied`}{How many replicates reported this finding,
#'     and whether they reported it identically. When `varied` is `TRUE` the
#'     pool list is the union across those replicates while the counts describe
#'     one of them, and the printed message says so.}
#' }
#'
#' Replicates are classified before they are merged, so a replicated execution
#' whose replicates reach genuinely different outcomes reports each one. A
#' design that exhausts its clusters in some replicates and merely runs short
#' in others emits both `samplyr_warning_census` and
#' `samplyr_warning_size_capped`, each naming only the pools that produced it.
#' The count of conditions tracks distinct findings, not replicate count.
#'
#' A field the event does not record is `NA`, never zero.
#'
#' `frame_digest` defaults to `"summary"`, so the ordinary way to read capping
#' is the `capped` column of `frame_summary(sample, detail = "pool")`. It
#' compares the executable target with the pool population, so a random-size
#' method realizing below its target is never reported as capped. Reading a
#' digest against a design that does not record the stage leaves `capped` as
#' `NA` where a shortfall appears, because which of the two it is cannot be
#' told without the design.
#'
#' `capped` marks pools that could not supply the target they were given, so
#' it agrees with `samplyr_warning_size_capped` pool for pool. It does not
#' mark a stratum whose target an allocation method had already reduced to
#' the stratum population: the digest records the post-cap target, and the
#' two are equal by the time the pool is written. Read the conditions for
#' allocation capping and for a stage census. The column reports what
#' selection could not deliver.
#'
#' Under `frame_digest = "none"` there is no digest to read and the condition
#' is the only record. Capturing it needs a calling handler, because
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
#' Every refusal carries a class, and all of them inherit
#' `samplyr_error`, so `tryCatch(..., samplyr_error = )` catches any of them.
#' The function pages describe each refusal in words. The tables below give
#' the class of each, the functions that raise it and the condition.
#'
#' Designs and frames:
#'
#' | Class | Raised by | When |
#' |---|---|---|
#' | `samplyr_error_stage_closed` | [stratify_by()], [cluster_by()], [draw()] | A `stratify_by()`, `cluster_by()` or second `draw()` on a stage that already has its `draw()` |
#' | `samplyr_error_draw_string_column` | [draw()] | A column argument given as a quoted string |
#' | `samplyr_error_draw_argument` | [draw()], [execute()], [validate_frame()] | An argument of `draw()` that cannot hold, such as a reserve take below 2 in a pool larger than its take |
#' | `samplyr_error_frame_count` | [execute()], [joint_expectation()] | A number of frames that is neither one nor one per stage |
#' | `samplyr_error_frame_invalid` | [validate_frame()], [execute()] | Missing, `NA` or mistyped values in a column a stage reads, on any unit it could reach |
#' | `samplyr_error_frame_incomplete_register` | [validate_frame()] | A unit reachable at one stage with no rows in the register of the next |
#' | `samplyr_error_frame_missing_parent` | [execute()] | A selected unit with no rows in the next frame under `on_empty = "error"` |
#' | `samplyr_error_phase_key_ambiguous` | [execute()], [as_svydesign()] | Phase identifiers that are not constant within a phase-2 unit |
#' | `samplyr_error_stage_parent_id` | [execute()], [frame_summary()] | A stage that selects elements with stages below it |
#' | `samplyr_error_prn_repeated_parent` | [as_svydesign()], [as_svrepdesign()], [joint_expectation()] | A stage drawn on PRNs below a stage that can select a unit more than once, in its phase or an earlier one, where the hits of a unit share their PRNs |
#' | `samplyr_error_panel_stage_reserve` | [execute()] | Panels assigned at the stage that sets `reserve` |
#' | `samplyr_error_modified_sample` | [as_svydesign()] and the other exports | A sample whose rows or design columns changed after execution, or a stage drawn from one |
#' | `samplyr_error_joint_frame_mismatch` | [joint_expectation()] | A frame that differs from the one the sample was drawn from |
#' | `samplyr_error_joint_method_unsupported` | [joint_expectation()] | A stage with no joint probabilities, such as one PSU per zone or `cube_wr` |
#' | `samplyr_error_exante_unsupported` | [exante_digest()], [frame_summary()] | A design whose pools depend on the realization, such as a stage below one drawn with replacement |
#' | `samplyr_error_size_capped` | [execute()], [validate_frame()], [exante_expectation()] | A pool smaller than its take at a stage that sets `on_capped = "error"` |
#'
#' Allocation and selection:
#'
#' | Class | Raised by | When |
#' |---|---|---|
#' | `samplyr_error_alloc_unused_aux` | [stratify_by()] | An allocation input the method does not read |
#' | `samplyr_error_alloc_min_infeasible` | [execute()] | A `min_n` that the allocation total cannot meet |
#' | `samplyr_error_alloc_max_infeasible` | [execute()] | A `max_n` that leaves the allocation total out of reach |
#' | `samplyr_error_alloc_unknown_strata` | [execute()], [validate_frame()] | A size in `n` or `frac` for a stratum no reachable unit belongs to |
#' | `samplyr_error_alloc_named_n_with_alloc` | [draw()] | A named or data-frame `n` beside `alloc` |
#' | `samplyr_error_svyplan_total_per_stratum` | [draw()] | A svyplan size giving one total for a stage stratified without `alloc` |
#' | `samplyr_error_svyplan_multivariable_strata` | [draw()] | A svyplan plan without the columns of a stage stratified by several variables |
#' | `samplyr_error_chance_rounding` | [execute()] | A balanced draw whose pool cannot keep its take after chances near 1 are rounded |
#' | `samplyr_error_mos_zero_sum` | [execute()], [validate_frame()] | A pool drawn by size with no positive measure of size |
#' | `samplyr_error_mos_positive_short` | [execute()], [validate_frame()] | Fewer units of positive size than the take, in a draw by size without replacement |
#' | `samplyr_error_variance_strata_mapping` | [execute()], [validate_frame()], [variance_estimators()] | Declared variance strata missing where a stratum draws units outside certainty |
#' | `samplyr_error_variance_strata_split` | [execute()], [validate_frame()], [variance_estimators()] | Declared variance strata that vary within a design stratum |
#' | `samplyr_error_variance_strata_singleton` | [execute()], [validate_frame()], [variance_estimators()] | A variance stratum with fewer than two units drawn outside certainty |
#' | `samplyr_error_variance_strata_unsupported` | [stratify_by()] and the exports | Variance strata with a method or route that does not read them |
#'
#' Linearized exports:
#'
#' | Class | Raised by | When |
#' |---|---|---|
#' | `samplyr_error_survey_argument` | [as_svydesign()], [as_svrepdesign()] | An argument the sample's export does not take, such as `pps` for an occasion or `stages` for a two-phase sample |
#' | `samplyr_error_survey_empty_sample` | [as_svydesign()], [as_svrepdesign()] | A sample with no rows |
#' | `samplyr_error_export_one_unit` | [as_svydesign()] | A first stage holding a single unit not taken with certainty, outside any stratum |
#' | `samplyr_error_lonely_psu` | [as_svydesign()] | A phase-1 stratum of one unit under `method = "full"` |
#' | `samplyr_error_pps_argument` | [as_svydesign()] | A `pps` value the export does not take |
#' | `samplyr_error_pps_rows_per_psu` | [as_svydesign()] | A `pps` matrix with a sample holding several rows per stage-1 unit |
#' | `samplyr_error_custom_random_wor_export` | [as_svydesign()] | A registered method of random size that is not declared as Poisson sampling |
#' | `samplyr_error_twophase_bridge` | [as_svydesign()] | Phase identifiers that do not identify the phase-1 rows phase 2 reaches |
#' | `samplyr_error_phase_cluster_spans_psu` | [as_svydesign()] | A phase-2 unit that spans several phase-1 primary units |
#' | `samplyr_error_twophase_phase1_pps` | [as_svydesign()] | A two-phase sample whose phase 1 was drawn with unequal probabilities without replacement |
#' | `samplyr_error_twophase_phase2_pps` | [as_svydesign()] | `pps` on a two-phase sample, or a phase 2 drawn by a method it cannot carry |
#' | `samplyr_error_twophase_phase2_wr` | [as_svydesign()] | A phase 2 drawn with replacement |
#' | `samplyr_error_twophase_stage_probs` | [as_svydesign()] | `method = "full"` on a phase 1 drawn with replacement above a later stage |
#' | `samplyr_error_twophase_wr_subsample` | [as_svydesign()] | `method = "full"` on a phase 2 subsampling clusters drawn with replacement |
#' | `samplyr_error_occasion_phase1_pps` | [as_svydesign()] | An occasion exported with `method` whose master was drawn with unequal probabilities without replacement |
#' | `samplyr_error_occasion_provisional` | [as_svydesign()] | The two-phase export of an occasion whose later stages are not all drawn |
#' | `samplyr_error_occasion_one_unit` | [as_svydesign()] | An occasion holding a single primary unit |
#' | `samplyr_error_reserve_unsettled` | [as_svydesign()] and the other exports | A sample whose reserve is not settled |
#' | `samplyr_error_srvyr_unsupported` | [as_survey_design()] | A frame stack, whose multiple-frame design srvyr does not convert |
#'
#' Replicate exports:
#'
#' | Class | Raised by | When |
#' |---|---|---|
#' | `samplyr_error_svrep_conversion_failed` | [as_svrepdesign()] | A design the chosen replicate type cannot convert |
#' | `samplyr_error_genrep_unsupported` | [as_svrepdesign()] | A design or argument `"gen_boot"` and `"fay_gen_rep"` do not take |
#' | `samplyr_error_svrep_twophase_unsupported` | [as_svrepdesign()] | A two-phase sample of a shape no replicate type takes |
#' | `samplyr_error_occasion_replicate_type` | [as_svrepdesign()] | `"rwyb"` for an occasion, or `"mrbbootstrap"` for one replicated by ultimate clusters |
#' | `samplyr_error_rwyb_singleton` | [as_svrepdesign()] | A noncertainty stratum of one unit whose variance RWYB needs |
#' | `samplyr_error_rwyb_missing_parents` | [as_svrepdesign()] | A sample that does not record the pools its later stages left empty |
#' | `samplyr_error_random_groups_input` | [as_svrepdesign()] | Random groups on a sample that does not hold every replicate of its execution |
#' | `samplyr_error_random_groups_shared` | [as_svrepdesign()] | Random groups over a selection the replicates share |
#' | `samplyr_error_variance_options` | [as_svrepdesign()] | A `variance_options` entry the type does not take |
#' | `samplyr_error_variance_indefinite` | [as_svrepdesign()] | A variance form that is not positive semidefinite under `psd = "refuse"` |
#' | `samplyr_error_variance_rank_limit` | [as_svrepdesign()] | An estimator rank above `max_rank` |
#' | `samplyr_error_variance_pool_too_large` | [as_svrepdesign()] | A two-phase component above `max_pool` |
#' | `samplyr_error_variance_sort_unavailable` | [as_svrepdesign()] | Successive differences on a sample without a frame digest |
#' | `samplyr_error_variance_columns_missing` | [as_svrepdesign()] | `balanced = "deville_tille"` without the balancing columns |
#' | `samplyr_error_variance_balanced_rank` | [as_svrepdesign()] | No more units than balancing constraints |
#' | `samplyr_error_variance_method_unsupported` | [as_svydesign()], [as_svrepdesign()] | A stage whose selection method or declared constraints have no variance form under the chosen export, such as `scps` or `lpm2` under linearization, or `balanced = "landing"` outside a `cube` |
#' | `samplyr_error_variance_frame_mismatch` | [as_svrepdesign()] | A frame in `variance_options` that differs from the one recorded |
#' | `samplyr_error_variance_joint_unavailable` | [as_svrepdesign()] | `pps_brewer = "syg"` or `minimum_replacement = "syg"` without the joint probabilities in the record |
#' | `samplyr_error_variance_singleton` | [as_svrepdesign()] | `minimum_replacement = "syg"` on a stratum holding a single extra hit |
#'
#' Multiple frames, panels and files:
#'
#' | Class | Raised by | When |
#' |---|---|---|
#' | `samplyr_error_stack_frames_membership_conflict` | [stack_frames()] | A unit with different memberships in two components |
#' | `samplyr_error_stack_frames_membership_missing` | [as_svrepdesign()] | A settled reserve list without its membership columns |
#' | `samplyr_error_frame_stack_coupled` | [as_svydesign()], [as_svrepdesign()] | A stack whose frames were drawn on the same permanent random numbers |
#' | `samplyr_error_survey_multiframe_sizes` | [as_svrepdesign()] | A component without the frame size a multiple-frame export needs |
#' | `samplyr_error_survey_multiframe_stages` | [as_svydesign()] | A component drawn in several stages |
#' | `samplyr_error_survey_multiframe_unsupported` | [as_svydesign()] | A component exported as drawn with replacement |
#' | `samplyr_error_register_mismatch` | [exante_overlaps()] | A register that differs from the frame its component recorded |
#' | `samplyr_error_share_weights_keys` | [share_weights()] | Keys that do not identify the rows of their side |
#' | `samplyr_error_occasion_master_mismatch` | [stack_periods()] | Elements drawn from different masters or different draws of one cohort |
#' | `samplyr_error_program_plan_panels` | [rotation_program()] | A plan meant to be drawn by panels, drawn whole |
#' | `samplyr_error_serialize_unsupported` | [write_design()], [design_json()], [read_design()] | A value a design file cannot hold exactly: identifiers beyond the exact integer range, a control expression other than bare columns with `desc()` or `serp()`, a value of another class, overlaps from [exante_overlaps()], or a weight-share record of another version |
#' | `samplyr_error_receipt_chained` | [replay_design()] | A chained receipt that does not record its earlier calls |
#' | `samplyr_error_receipt_no_seed` | [replay_design()] | An earlier call run without a seed |
#' | `samplyr_error_replay_frame_count` | [replay_design()] | A wrong number of frames |
#' | `samplyr_error_replay_occasion` | [replay_design()] | A record whose panels and pools contradict each other |
#' | `samplyr_error_replay_phase_frame` | [replay_design()] | A phase whose frame is not the modified sample it was drawn from |
#' | `samplyr_error_replay_replicate` | [replay_design()] | A recorded replicate that the call did not draw |
#' | `samplyr_error_panel_record_unsupported` | [replay_design()] | A panel record of an algorithm or version this samplyr does not know |
#' | `samplyr_error_panel_record_malformed` | [replay_design()] | A panel record that lacks what its version requires |
#'
#' A stack whose frames share a permanent random number for some of their
#' common units, fewer than most, is not refused. Its exports warn with
#' `samplyr_warning_frame_stack_prn_shared` (see [stack_frames()]).
#'
#' @name execution_conditions
#' @family execution
#' @seealso [execute()] which raises them, [frame_summary()] whose `capped`
#'   column is the ordinary way to read capping, [validate_frame()] to catch
#'   frame problems before executing
NULL

#' Execute a sampling design
#'
#' `execute()` runs a sampling design against one or more data frames,
#' producing a sampled dataset with appropriate weights and metadata.
#'
#' @param .data A `sampling_design` object to start a new execution, or a
#'   partially executed `tbl_sample` to continue the remaining stages of its
#'   stored design.
#' @param ... Data frame(s) to sample from: one frame for a single-stage
#'   design or a shared hierarchy, or one frame per stage in stage order. A
#'   `tbl_sample` passed here while `.data` is a new `sampling_design` starts
#'   a new sampling phase rather than continuing that sample's stages.
#'   Ordinary input frames must have unique column names and must not use
#'   columns reserved for execution output, such as `.weight`, `.sample_id`,
#'   `.stage`, `.weight_k`, or `.fpc_k` for stage `k`. Frames are matched by
#'   position, so a name given here is a label. A label resembling an
#'   argument below (`seedd`, or the singular `stage`, `rep`, `panel`) is
#'   refused, because those arguments follow `...` and are matched exactly.
#'
#'   A single unnamed list of data frames is the same call, for code that
#'   already holds the frames, such as a loop over registers or
#'   [replay_design()]. Mixing it with separate frames is refused. Names
#'   inside the list are frame labels, so a misspelled argument must be
#'   written outside it to be reported as one. See [frame_input_grammar].
#' @param stages Integer vector of the stages to execute, or `NULL`
#'   (default) for all remaining stages. From a `sampling_design` it must
#'   start at stage 1, so an operational workflow can stop after its first
#'   contiguous batch of stages. From a partial `tbl_sample` it must start at
#'   the next unexecuted stage.
#' @param seed Integer random seed, between `-.Machine$integer.max` and
#'   `.Machine$integer.max`. A given seed leaves the session's random number
#'   stream untouched. With `seed = NULL`, selection draws from the session
#'   stream and advances it, and [replay_design()] refuses the resulting
#'   sample because its receipt cannot reproduce it. A call that continues a
#'   sample, or draws a new phase from one, with the seed that sample
#'   recorded restarts its stream, so the two selections are not
#'   independent. It warns with `samplyr_warning_stage_seed_reused` when
#'   both calls draw at random, that is outside permanent random numbers and
#'   stages that take every unit.
#' @param panels Rotation groups (panels) to partition the sample into, as an
#'   integer count, a rotation schedule (a data frame with integer `panel`
#'   and `period` columns, an optional integer `subround` column that splits
#'   a period into occasions, an optional logical `active` column and an
#'   optional integer `visit` column that opens cohorts), or an
#'   `svyplan_schedule` from [svyplan::design_schedule()]. [subrounds()]
#'   partitions it into the subrounds of one period instead, each unit
#'   visited once.
#'   The output gains a `.panel` column, and only a sample drawn with a
#'   schedule or periods can be materialized by `period`. Default `NULL`
#'   means no panels. Cannot be combined with `reps`, or redeclared on a
#'   sample that already carries an assignment. [panel_assignment] describes
#'   the assignment and the schedules.
#' @param panel_stage Stage whose selected units are assigned to panels, as a
#'   single stage number, or `NULL` (the default) for the first executed stage.
#'   Accepted only alongside `panels`. The stage must be one the execution
#'   completes, and not the stage that sets `reserve` in [draw()]. Later stages
#'   inherit their ancestor's panel, so assigning below stage 1 rotates units
#'   inside parents that stay in the survey. [panel_assignment] explains what
#'   that changes, including how it can bias estimates over time.
#' @param small_pool What to do when a rotation schedule would leave a pool
#'   with no unit to activate at some occasion. `"error"` (the default, reached
#'   by `NULL`) refuses the assignment, and `"permanent"` activates those units
#'   at every occasion and warns with `samplyr_warning_panel_small_pool`.
#'   Meaningful only with a schedule. See [panel_assignment].
#' @param period,subround Occasions of a master that carries a panel
#'   assignment, or `NULL` (default). An occasion is one `(period, subround)`
#'   pair of the stored schedule. `period` alone names whole periods, and
#'   with `subround` the two are matched as pairs, position by position, under
#'   the recycling rule of `tibble()`: equal lengths or length 1. So
#'   `period = 3, subround = 1:2` is the first two subrounds of period 3, and
#'   `period = c(1, 1, 2), subround = c(2, 3, 1)` a rolling window across
#'   two periods. A cross is built with `expand.grid()`. `subround` without
#'   `period` is refused, and so are a pair named twice and a pair the
#'   schedule does not hold.
#'
#'   They have two uses, told apart by whether a frame is given. Without a
#'   frame, `execute(master, period = p, subround = s)` materializes those
#'   occasions. It activates the panels the stored schedule declares active
#'   and compounds the exact activation factor into `.weight`. An occasion
#'   selects units the master already assigned, under the policy the master
#'   froze, so it takes none of `seed`, `stages`, `panels`, `panel_stage`,
#'   `small_pool`, `reps` or `frame_digest`. Each is refused by name rather
#'   than ignored. Several occasions pool into one sample whose rows carry
#'   `.period` and `.subround` ([panel_assignment] gives the weights). With
#'   a frame, `execute(master, listing, period = p, subround = s)` draws the
#'   master's remaining stages under the units whose cohort opens at that
#'   occasion, the units of that subround for [subrounds()], and returns the
#'   master. It takes one occasion, accepts `seed` and `stages`, refuses the
#'   other arguments, and takes a master with a rotation schedule or
#'   periods. The section "Drawing the later stages occasion by occasion" of
#'   [panel_assignment] gives the calls.
#' @param response_status A column of the sample that holds the final
#'   disposition of each listed unit, in the terms of the AAPOR Standard
#'   Definitions: whether the unit was eligible and whether it responded.
#'   It settles the stage that sets `reserve` in [draw()].
#'   `execute(sample, response_status = col)` takes no other argument. The
#'   column holds AAPOR codes, classified by their leading digit, or the words
#'   `"interview"`, `"noninterview"`, `"unknown"` and `"ineligible"`, with
#'   `NA` for a reserve unit the field did not release. Every unit of the
#'   take needs a code. [reserve_lists] gives the codes and the protocol.
#' @param reps Integer number of independent replicate samples to draw (>= 2),
#'   or `NULL` (default) for a single sample. The replicates are stacked in
#'   one `tbl_sample` with a `.replicate` column (integer 1 through `reps`).
#'   Their seeds are drawn from `seed`, since consecutive seeds do not give
#'   independent draws in R, and kept in
#'   `attr(sample, "metadata")$replicate_seeds`, so replicate `r` alone is
#'   `execute(design, frame, seed = replicate_seeds[r])`. Cannot be combined
#'   with `panels` or with stages that use permanent random numbers. A
#'   replicated sample continued, or used as a phase-2 frame, carries its
#'   replicates into the stages run now, and these cannot use permanent
#'   random numbers either. One replicate kept with
#'   `filter(.replicate == r)` exports as a sample of its own. Once settled,
#'   shared with [share_weights()], continued or used as a phase-2 frame, it
#'   no longer counts the other replicates, and its receipt records which
#'   replicate it was.
#'   `as_svrepdesign(type = "random_groups")` estimates variance from the
#'   spread of the replicates, for any selection method.
#' @param frame_digest Controls the frame digest, a compact execution
#'   manifest recorded with the sample and read by [frame_summary()]. The
#'   digest never affects selection, weights, or estimation. `"summary"`
#'   (default) records selection pools, resolved chances (exact for cluster
#'   stages, constant or quantile-compressed for element stages), and the
#'   selected-unit trace. `"full"` keeps exact per-unit chances for element
#'   stages too. `"none"` records no digest and skips trace construction for
#'   minimum execution overhead. `"summary"` saves storage, not time.
#'   Compressing the chances can take longer than keeping them all, so
#'   `"none"` is the mode for repeated executions such as a simulation loop.
#'
#'   When one universe frame feeds every stage, later stages also record the
#'   pools their realization never reached, with chances resolved from the
#'   design (`chance_status = "design_resolved"`), which gives complete
#'   universe denominators without the frame. A stage continuation extends
#'   the digest of its input sample, and an input without a valid digest
#'   yields none. Replicates share one population structure with their own
#'   traces. A replicated multi-stage execution keeps only the stage prefix
#'   shared by all replicates, with status `"partial"`, as [frame_summary()]
#'   describes. Replicated multi-phase and replicated-continuation executions
#'   record no digest.
#'
#'   A digest is not anonymized. Its selection trace keeps the identifiers
#'   of realized units (frame-derived cluster keys or row indices), even
#'   under `"summary"`, so treat the sample and any serialized execution
#'   receipt as potentially confidential.
#'
#' @return A `tbl_sample`: a data frame subclass carrying the selected rows,
#'   the design that produced them, and generated columns recording the
#'   selection. Those are `.sample_id`, `.stage`, `.weight`, the per-stage
#'   `.weight_k`,
#'   `.fpc_k`, `.draw_k` and `.certainty_k`, `.reserve_k` at a stage that
#'   sets `reserve` in [draw()], `.zone_1` and `.variance_group_1` for a zoned
#'   certainty plan, `.replicate` or `.panel` when `reps` or
#'   `panels` is used, `.phase1_row` and `.phase1_draw_k` in a phase drawn
#'   from an earlier phase's sample, `.visit` in an occasion, and `.period`
#'   and `.subround` for a window of several occasions.
#'   [sample_columns] documents what each one holds.
#'
#' @details
#' # Forms of a call
#'
#' The first argument, whether a frame follows it and one defining option
#' decide what a call does.
#'
#' | Call | Operation | Random numbers |
#' |---|---|---|
#' | `execute(design, frame)` | Draw a new sample | Yes |
#' | `execute(design, frame, stages = 1)` | Draw the first stages only | Yes |
#' | `execute(partial, listing)` | Continue the remaining stages | Yes |
#' | `execute(design2, sample1)` | Start a new phase from an earlier sample | Yes |
#' | `execute(design, frame, reps = 10)` | Draw independent replicates | Yes |
#' | `execute(design, frame, panels = schedule)` | Draw a master and assign panels | Yes |
#' | `execute(master, listing, period = 2)` | Draw the later stages of one occasion | Yes |
#' | `execute(master, period = 2)` | Materialize stored occasions | No |
#' | `execute(program, period = 2)` | Collect an occasion of a [rotation_program()] | No |
#' | `execute(listed, response_status = col)` | Settle a reserve | No |
#'
#' A `tbl_sample` in first position continues its own design, whereas one
#' passed as the frame starts a new phase. The arguments and the sections
#' below describe each form.
#'
#' # Multi-stage with a single frame
#' For hierarchical data where all stages are in one frame, pass that one
#' frame. It must contain all clustering variables and represent the stage
#' hierarchy correctly. Lower-stage IDs may repeat across different parents,
#' because `samplyr` resolves them using the full ancestry from earlier
#' stages.
#'
#' # Multi-stage with one frame per stage
#' When each stage has its own register, pass one frame per stage. The
#' number of frames schedules the stages: one frame is a shared hierarchy
#' covering all of them, one frame per stage gives each its own, and any
#' other count is refused.
#'
#' Registers are supplied whole. Each is restricted to the units its parent
#' stage selected, and the variables earlier stages introduced are carried
#' onto it, so a lower register need not be pre-filtered or duplicate the
#' upper stages' stratification columns. A register may legitimately omit a
#' carried stratum, but one whose own copy of it disagrees is an error.
#' Each earlier stage's measure of size (`mos`) is carried too, so the sample
#' keeps what every stage's inclusion probabilities were computed from. A
#' register holding a column of the same name keeps its own, and a stage
#' that selects on that name must find it in its own register.
#'
#' Before any stage draws, every later stage is checked on all the units it
#' could reach, as [validate_frame()] checks them, so a defect in a unit the
#' seed happens to skip is still refused.
#'
#' This form, the single-hierarchy form, and the stage continuation below
#' run the same stage transition. Under one shared RNG stream, and with
#' `stages` given on every intermediate call, all three draw the same
#' sample.
#'
#' # Partial execution (operational sampling)
#' `stages` executes only the stages named, returning a partial `tbl_sample`.
#' Fieldwork then produces the next stage's frame, and passing the partial
#' sample back as `.data` continues the same design. [frame_input_grammar]
#' states how a continuation interprets its frame, when it asks for
#' `stages`, and how it differs from starting a new phase on a sample.
#'
#' # Settling a reserve
#'
#' `execute(sample, response_status = col)` settles a stage that sets
#' `reserve` in [draw()] from the codes the field recorded, and returns the
#' respondents with their weights. [reserve_lists] gives the workflow, the
#' codes, the weights and what a settled sample can do next.
#'
#' # Drawing the later stages occasion by occasion
#'
#' A master split into [subrounds()], or drawn with a rotation schedule,
#' can have its later stages drawn one occasion at a time as listing
#' proceeds, with `execute(master, listing, period = p, subround = s)`.
#' [panel_assignment] gives what each call draws, what the listing needs,
#' and what a master partly drawn can and cannot do.
#'
#' # Multi-phase sampling
#' `execute(new_design, previous_sample)` starts a new phase, with the
#' earlier sample as the frame of a new design rather than `.data` carrying
#' unexecuted stages. Weights compound across phases, and [as_svydesign()]
#' exports this path through [survey::twophase()].
#'
#' A later stage of the new phase can be drawn from a separate listing, as
#' in `execute(new_design, previous_sample, listing)`. A listed row then
#' takes the previous-phase weight of the unit it is listed under. When the
#' previous phase gave that unit's rows different weights, a listed row has
#' no single weight and the call is refused. Draw that stage from the previous
#' phase's sample instead.
#'
#' # Weights
#'
#' `.weight` is the product of the per-stage weights and of the phase weights
#' across phases. [sample_columns] gives the formulas.
#'
#' # Large frames
#'
#' A partial execution on one frame keeps every row under the units it
#' selected, because the continuation draws the next stage from those
#' rows. On a frame of persons, the stage-1 sample of a two-stage design
#' holds every person of the selected EAs. Drawing stage 1 from a register
#' of the EAs, one row per EA, keeps the partial sample to one row per
#' selected EA, and the person frame is passed when the design continues,
#' as in `execute(partial, persons)`. It is the same design.
#' [frame_input_grammar] states how a continuation interprets its frame.
#'
#' A factor column keeps all of its levels in the sample, as R keeps them
#' in any subset of a factor. A household id stored as a factor with a
#' million levels therefore weighs about as much in a sample of a few
#' thousand rows as in the frame. samplyr leaves the levels as they are,
#' since they are part of the data. `droplevels()` on the sample removes
#' them, and ids stored as character in the frame avoid them.
#'
#' A materialized occasion keeps its master as its first phase, which its
#' survey export uses. `saveRDS()` of an occasion therefore writes the master
#' too, again in every file and for every occasion saved. Saving the master
#' alone is enough, since `execute(master, period = p)` gives back the same
#' occasion and draws no random numbers.
#'
#' # When a design cannot be realized as written
#'
#' A pool holding fewer units than the stage asks for is selected whole,
#' which makes the design non-self-weighting. `execute()` reports this and
#' four related outcomes as classed conditions carrying a `payload`. With the
#' default digest, the `capped` column of
#' `frame_summary(sample, detail = "pool")` shows capping after the fact.
#' [execution_conditions] gives the five classes, their payload fields, and
#' how to capture one when no digest is kept.
#'
#' @examples
#' # Basic SRS execution
#' sample <- sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 1234)
#' sample
#'
#' # Stratified execution with proportional allocation
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 5789)
#' table(sample$region)
#'
#' # Two-stage cluster sample execution
#' zwe_frame <- zwe_eas |>
#'   dplyr::mutate(district_hh = sum(households), .by = district)
#'
#' sample <- sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 20, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 10) |>
#'   execute(zwe_frame, seed = 3)
#' length(unique(sample$district))  # 20 districts selected
#'
#' # Partial execution: stage 1 only
#' design <- sampling_design() |>
#'   add_stage(label = "EAs") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 5, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Households") |>
#'     draw(n = 12)
#'
#' # Execute only stage 1 to get selected EAs
#' selected_eas <- execute(design, bfa_eas, stages = 1, seed = 2)
#' nrow(selected_eas)  # Number of selected EAs
#'
#' # Continuation: the listing produced by fieldwork becomes the next frame,
#' # and the partial sample is passed back as `.data`
#' listing <- selected_eas |>
#'   as.data.frame() |>
#'   dplyr::reframe(hh_id = seq_len(20), .by = ea_id)
#' sample <- selected_eas |> execute(listing, seed = 43)
#' nrow(sample)  # 12 households in each selected EA
#'
#' ## Later stages drawn one subround at a time
#' monthly <- sampling_design() |>
#'   add_stage("EAs") |> stratify_by(region) |> cluster_by(ea_id) |>
#'     draw(n = 12, method = "pps_systematic", mos = households) |>
#'   add_stage("Households") |> draw(n = 5) |>
#'   execute(bfa_eas, stages = 1, seed = 1, panels = subrounds(12))
#' # The EAs of month 3 go to the listing team
#' month_3 <- dplyr::filter(as.data.frame(monthly), .panel == 3)
#' listing_3 <- dplyr::reframe(month_3, hh_id = seq_len(20), .by = ea_id)
#' monthly <- execute(monthly, listing_3, period = 1, subround = 3, seed = 103)
#' monthly  # the master, with month 3's households drawn
#' nrow(execute(monthly, period = 1, subround = 3))  # month 3's sample
#'
#' ## One frame per stage
#' # Frames map to stages by position: districts first, then EAs
#' districts <- dplyr::distinct(zwe_eas, province, district)
#' two_stage <- sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 8) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 3)
#' sample <- two_stage |> execute(districts, zwe_eas, seed = 424)
#' length(unique(sample$district))  # 8 districts, 3 EAs each
#'
#' # The same call with the frames held as a list
#' registers <- list(districts, zwe_eas)
#' same <- two_stage |> execute(registers, seed = 424)
#' identical(sample$.sample_id, same$.sample_id)
#'
#' ## Multi-phase
#' # The previous phase's sample is the new phase's frame
#' phase1 <- sampling_design() |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 42)
#' phase2 <- sampling_design() |>
#'   draw(n = 50) |>
#'   execute(phase1, seed = 123)
#' nrow(phase2)  # weights compound across both phases
#'
#' # Replicated sampling: 5 independent draws
#' sample <- sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 42, reps = 5)
#' table(sample$.replicate)  # 100 per replicate
#'
#' # Rotating panel: 4 rotation groups
#' sample <- sampling_design() |>
#'   draw(n = 200) |>
#'   execute(bfa_eas, seed = 1, panels = 4)
#' table(sample$.panel)  # 50 per panel
#'
#' @seealso
#' [sampling_design()] for creating designs,
#' [frame_input_grammar] for the frame forms every verb accepts,
#' [sample_columns] for what the generated columns hold,
#' [execution_conditions] for what `execute()` signals when a design cannot
#' be realized as written,
#' [get_design()] for extracting metadata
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
  frame_digest = c("summary", "full", "none")
) {
  local_key_loc_cache()
  response_status <- rlang::enquo(response_status)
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

  # Settling reads the codes of a list that is already drawn.
  if (!quo_is_null(response_status)) {
    return(settle_reserve(
      .data,
      response_status,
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

  execution_environment <- capture_execution_environment()

  # A program can only materialize an occasion.
  if (is_rotation_program(.data)) {
    if (is_null(occasion)) {
      abort_samplyr(
        c(
          "A rotation program is executed one occasion at a time.",
          "i" = "{.code execute(program, period = p, subround = s)}
                 materializes one occasion."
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

  # A listing with an occasion draws that occasion's later stages.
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

  # Materialize occasions before frame normalization.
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
      "At least one data frame must be provided",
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
        "{.arg reps} must be a single integer >= 2",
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
      "{.arg .data} must be a {.cls sampling_design} or {.cls tbl_sample}",
      class = "samplyr_error_design_expected"
    )
  }

  # Resolve frames before consuming RNG state.
  schedule <- stage_frame_schedule(design, frames, stages, executed)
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
        cli_warn(
          c(
            "The frame sample is a partial result of the same design.",
            stage_hint,
            "i" = "If a new phase is intended, this execution is valid and
                   will be exported through {.fn survey::twophase}."
          ),
          class = "samplyr_warning_same_design_frame"
        )
      }

      if (!status$ok) {
        mods <- union(status$mods, status$inherited)
        cli_warn(
          c(
            "The {role} sample was modified after execution ({.field {mods}} changed).",
            "i" = "Its weights and design metadata are used as-is for the new selection.",
            if (identical(role, "input")) {
              c(
                "i" = "The continued sample keeps this status, so
                     {.fn as_svydesign} and {.fn as_svrepdesign} refuse it."
              )
            } else {
              c(
                "i" = "{.fn as_svydesign} and {.fn as_svrepdesign} refuse the
                     new phase, except random groups of replicates. To
                     subsample some units, draw from the sample as executed
                     with the screening variable as a stratum, then subset
                     the exported design."
              )
            },
            stage_hint,
            "i" = "If rows were removed to define a subpopulation, prefer restricting the frame before executing."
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
              "i" = "PRN produces identical samples across replicates.",
              "i" = "Use a loop with different PRN vectors for coordinated repeated sampling."
            ),
            class = "samplyr_error_execute_argument"
          )
        }
        if (has_prn) {
          abort_samplyr(
            c(
              "A replicated sample cannot run a stage that uses permanent
             random numbers.",
              "i" = "Each replicate would draw the same units wherever the
                   replicates share a pool, so they would not be
                   independent.",
              "i" = "Run the stage on each replicate with its own PRN vector,
                   or draw the stage without {.arg prn}."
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
              "Cannot add new replicates when the frame is already replicated.",
              "i" = "The frame has {n_replicates(frames[[1]])} replicates."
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
            "Cannot add new replicates to an already-replicated sample.",
            "i" = "The input sample already has {n_replicates(.data)} replicates."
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
  if (is_null(reps)) {
    warn_reused_stage_seed(
      result,
      seed,
      linked = c(list(.data), frames),
      stages = schedule$stages,
      call = user_call
    )
  }
  result
}

#' Report a stray argument that landed in execute()'s dots as a frame
#'
#' `stages`, `seed`, `panels`, `reps` and `frame_digest` all sit after `...`,
#' so R matches them exactly and a near miss lands here as an extra frame.
#' Naming the stray argument beats reporting its position, which describes
#' the wrong problem.
#'
#' This reads the call's own argument names, so it runs before the frames are
#' normalized: inside a list, a name is a frame label and must never be read
#' as a misspelled argument.
#' @noRd
check_execute_dot_names <- function(dots, call = rlang::caller_env()) {
  reserved <- c(
    "stages",
    "seed",
    "panels",
    "panel_stage",
    "small_pool",
    "reps",
    "period",
    "subround",
    "response_status",
    "frame_digest"
  )
  nms <- names(dots) %||% rep("", length(dots))

  for (i in seq_along(dots)) {
    name <- nms[[i]]
    if (identical(name, "wave")) {
      abort_samplyr(
        c(
          "{.fn execute} names an occasion by {.arg period} and an optional
           {.arg subround}.",
          "x" = "It received {.arg wave}.",
          "i" = "Write {.code execute(master, period = p)} for a whole
                 period, or {.code execute(master, period = p, subround = s)}
                 for one occasion."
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
#' `collected` says where the frames came from, which is what a name means. On
#' the call's own arguments a name can be a misspelled argument, so it is
#' diagnosed as one. Inside a list it is a frame label, as documented, and a
#' bad member is a bad frame rather than a stray argument.
#' @noRd
check_execute_dots <- function(
  frames,
  collected = FALSE,
  call = rlang::caller_env()
) {
  reserved <- c(
    "stages",
    "seed",
    "panels",
    "panel_stage",
    "small_pool",
    "reps",
    "period",
    "subround",
    "response_status",
    "frame_digest"
  )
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

#' The version of a loaded package, written as `packageVersion()` writes it
#'
#' The loaded namespace is the code that runs. An update installed during
#' the session changes the version on disk, not that code.
#' @noRd
loaded_version <- function(pkg) {
  as.character(package_version(unname(getNamespaceVersion(pkg))))
}

#' Capture the implementation state that affects a sample realization
#' @noRd
capture_execution_environment <- function() {
  rng <- RNGkind()
  list(
    language = list(
      name = "R",
      version = as.character(getRversion())
    ),
    packages = list(
      samplyr = loaded_version("samplyr"),
      sondage = loaded_version("sondage"),
      svyplan = loaded_version("svyplan")
    ),
    rng = list(
      kind = unname(rng[[1]]),
      normal_kind = unname(rng[[2]]),
      sample_kind = unname(rng[[3]])
    )
  )
}

#' A replicate part skips its integrity record and digest validation. The
#' stacked sample gets both.
#' @noRd
execute_design <- function(
  design,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "summary",
  digest_depth = Inf,
  replicate_part = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  stages <- schedule$stages
  frames <- schedule_frames(schedule)

  # Fingerprint the supplied frame before phase preparation.
  supplied_frames <- frames

  prev_phase <- NULL
  for (i in seq_along(frames)) {
    prepared <- prepare_multiphase_frame(frames[[i]])
    frames[[i]] <- prepared$frame
    if (!is_null(prepared$prev_phase)) {
      prev_phase <- prepared$prev_phase
    }
  }

  # Validate phase keys before clustering can collapse rows.
  phase_link_vars <- phase_link_vars_of(prev_phase)
  check_phase_key_invariance(schedule, design, phase_link_vars, prev_phase)

  current_sample <- NULL
  previous_stage_idx <- NULL
  all_prior_cluster_vars <- character(0)
  empty_parents <- list()
  empty_pools <- list()
  prn_record <- NULL
  collect_trace <- !identical(frame_digest, "none")
  stage_traces <- if (collect_trace) vector("list", length(stages)) else NULL
  stage_used_frames <- if (collect_trace) {
    vector("list", length(stages))
  } else {
    NULL
  }

  for (i in seq_along(stages)) {
    stage_idx <- stages[i]
    frame <- frames[[i]]
    stage_spec <- design$stages[[stage_idx]]
    prev_stage_for_frame <- if (is_null(previous_stage_idx)) {
      NULL
    } else {
      design$stages[[previous_stage_idx]]
    }

    is_final_stage_of_execution <- (i == length(stages))
    is_final_stage_of_design <- (stage_idx == length(design$stages))
    is_final_stage <- is_final_stage_of_execution || is_final_stage_of_design

    hits_listed <- stage_frame_lists_hits(
      design,
      stage_idx,
      frame,
      prev_phase$sample
    )
    if (!is_null(current_sample)) {
      entry <- schedule$entries[[i]]
      linked <- link_stage_frame(
        frame,
        current_sample,
        design = design,
        stage_idx = stage_idx,
        frame_index = entry$frame_index,
        frame_label = entry$frame_label,
        phase_link_vars = phase_link_vars
      )
      frame <- linked$frame
      empty_parents <- add_empty_parents(
        empty_parents,
        stage_idx,
        linked$empty_parents,
        linked$empty_rows
      )
    }

    step <- execute_single_stage(
      frame = frame,
      stage_spec = stage_spec,
      stage_num = stage_idx,
      previous_sample = current_sample,
      previous_stage_spec = prev_stage_for_frame,
      is_final_stage = is_final_stage,
      all_prior_cluster_vars = all_prior_cluster_vars,
      parent_levels = ancestor_cluster_levels(design, stage_idx),
      inherited_strata = collect_ancestor_strata_vars(design, stage_idx),
      trace_mode = frame_digest
    )
    empty_pools <- add_empty_pools(
      empty_pools,
      stage_idx,
      step$empty_pools,
      current_sample
    )
    current_sample <- step$sample
    prn_record <- add_prn_record(
      prn_record,
      prn_record_entry(
        design,
        stage_idx,
        current_sample,
        executed = TRUE,
        hits_listed = hits_listed
      )
    )
    if (collect_trace) {
      stage_traces[[i]] <- step$trace
      stage_used_frames[[i]] <- step$frame
    }

    # An empty random-size draw ends the selection.
    if (nrow(current_sample) == 0) {
      break
    }

    if (!is_null(stage_spec$clusters)) {
      all_prior_cluster_vars <- unique(c(
        all_prior_cluster_vars,
        stage_spec$clusters$vars
      ))
    }
    previous_stage_idx <- stage_idx
  }

  panel_assignment <- NULL
  if (!is_null(panels) && nrow(current_sample) > 0) {
    check_cohort_stages(
      panels,
      design,
      panels$stage %||% stages[1],
      stages,
      call = call
    )
    context <- panel_assignment_context(
      design,
      panels$stage %||% stages[1],
      current_sample,
      call = call
    )
    # A unit whose later stages found nothing is still a unit of its panel,
    # as it is when the later stages are drawn after the assignment.
    gone <- vanished_assignment_units(empty_parents, current_sample, context)
    units <- if (nrow(gone) > 0L) {
      vctrs::vec_rbind(current_sample, gone)
    } else {
      current_sample
    }
    assigned <- assign_panels(units, panels, context, call = call)
    current_sample <- if (nrow(gone) > 0L) {
      vctrs::vec_slice(assigned$sample, seq_len(nrow(current_sample)))
    } else {
      assigned$sample
    }
    empty_parents <- panel_empty_parents(
      empty_parents,
      assigned$sample,
      context$key_vars
    )
    panel_assignment <- assigned$record
  }

  if (
    !is_null(prev_phase) &&
      "._prev_phase_weight" %in% names(current_sample)
  ) {
    current_sample$.weight <- current_sample$.weight *
      current_sample$._prev_phase_weight
    current_sample$._prev_phase_weight <- NULL
    check_compound_weights(current_sample$.weight)
  }

  digest <- NULL
  if (!identical(frame_digest, "none")) {
    # Digest failure must not discard a valid sample.
    digest <- tryCatch(
      build_frame_digest(
        design = design,
        stage_ids = stages,
        stage_traces = stage_traces,
        stage_frames = stage_used_frames,
        input_frames = supplied_frames,
        mode = frame_digest,
        sample = current_sample,
        depth = digest_depth,
        validate = !replicate_part
      ),
      error = function(e) {
        cli_warn(
          c(
            "The frame digest could not be recorded for this execution.",
            "i" = conditionMessage(e)
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }

  result <- new_tbl_sample(
    data = current_sample,
    design = design,
    stages_executed = stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(current_sample),
      executed_at = Sys.time(),
      panels = panels$k,
      panel_assignment = panel_assignment,
      prev_phase = prev_phase,
      execution_environment = execution_environment,
      integrity = if (!replicate_part) {
        sample_integrity_record(current_sample, design, stages)
      },
      frame_digest = digest,
      frame_schedule = schedule_record(schedule),
      empty_parents = empty_parents,
      empty_pools = empty_pools,
      prn_record = prn_record
    )
  )
  inform_prn_repeated_parent(result)
  result
}

#' @noRd
execute_replicated <- function(
  .data,
  schedule,
  seed,
  reps,
  executor = "design",
  execution_environment,
  frame_digest = "none",
  call = caller_env()
) {
  rlang::local_error_call(call)
  # Replicates continued from one replicate of a stack continue a sample of
  # its own, which its parent record must name for a receipt to replay.
  if (identical(executor, "continuation")) {
    .data <- normalize_extracted_replicate(.data)
  }
  local_replicate_memo()
  results <- vector("list", reps)
  rep_digests <- vector("list", reps)
  collect_digest <- executor == "design" &&
    !identical(frame_digest, "none")
  inherited_empty <- if (is_tbl_sample(.data)) {
    attr(.data, "metadata")$empty_parents
  } else {
    list()
  }
  empty_parents <- inherited_empty
  inherited_pools <- if (is_tbl_sample(.data)) {
    attr(.data, "metadata")$empty_pools
  } else {
    list()
  }
  empty_pools <- inherited_pools
  rep_seeds <- replicate_seed_values(seed, reps)
  # Stages whose structure differs between replicates are merged away.
  prefix <- list(depth = Inf, seen = list())

  for (r in seq_len(reps)) {
    rep_seed <- rep_seeds[r]

    run_one <- function() {
      rlang::local_error_call(caller_env())
      if (executor == "design") {
        execute_design(
          .data,
          schedule,
          rep_seed,
          panels = NULL,
          execution_environment = execution_environment,
          frame_digest = if (collect_digest) frame_digest else "none",
          digest_depth = prefix$depth,
          replicate_part = TRUE
        )
      } else {
        execute_continuation(
          .data,
          schedule,
          rep_seed,
          panels = NULL,
          execution_environment = execution_environment,
          replicate_part = TRUE
        )
      }
    }

    result <- tag_replicate_events(
      if (!is_null(rep_seed)) {
        withr::with_seed(rep_seed, run_one())
      } else {
        run_one()
      },
      replicate = r
    )

    if (collect_digest) {
      rep_digests[[r]] <- attr(result, "metadata")$frame_digest
      prefix <- update_digest_prefix(prefix, rep_digests[[r]])
    }
    # Keep only what this replicate added to the carried record.
    added <- attr(result, "metadata")$empty_parents
    added <- added[setdiff(seq_along(added), seq_along(inherited_empty))]
    empty_parents <- c(empty_parents, tag_empty_parents(added, r))
    empty_pools <- carry_empty_pools(
      empty_pools,
      attr(result, "metadata")$empty_pools,
      inherited_pools,
      r
    )
    df <- as.data.frame(result)
    df$.replicate <- rep.int(r, nrow(df))
    results[[r]] <- df
  }

  digest <- NULL
  if (collect_digest) {
    digest <- tryCatch(
      merge_replicated_digests(rep_digests),
      error = function(e) {
        cli_warn(
          c(
            "The frame digest could not be recorded for this replicated
           execution.",
            "i" = conditionMessage(e)
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }

  combined <- stack_replicates(results)
  combined$.sample_id <- seq_len(nrow(combined))

  # Derive metadata from inputs, not the last loop iteration.
  the_design <- if (is_sampling_design(.data)) .data else get_design(.data)
  the_stages <- if (executor == "design") {
    schedule$stages
  } else {
    c(get_stages_executed(.data), schedule$stages)
  }

  integrity <- sample_integrity_record(combined, the_design, the_stages)
  integrity$replicate_hashes <- replicate_integrity_hashes(
    combined,
    integrity$cols,
    seq_len(reps),
    rows = replicate_blocks(results)
  )

  new_tbl_sample(
    data = combined,
    design = the_design,
    stages_executed = the_stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      reps = reps,
      replicate_seeds = rep_seeds,
      replicate_rows = setNames(
        vapply(results, nrow, integer(1)),
        as.character(seq_len(reps))
      ),
      continued_from = if (identical(executor, "continuation")) {
        continuation_parent_record(.data)
      },
      prev_phase = attr(result, "metadata")$prev_phase,
      execution_environment = execution_environment,
      integrity = integrity,
      frame_digest = digest,
      frame_schedule = schedule_record(schedule),
      empty_parents = empty_parents,
      empty_pools = empty_pools,
      # A replicated run draws no PRN stage, so the record is the parent's.
      prn_record = sample_prn_record(.data),
      # Each replicate ran every stage and phase itself, or shares only a
      # phase 1 that could select nothing else.
      replicates_complete = identical(executor, "design") &&
        shares_no_random_phase(attr(result, "metadata")$prev_phase)
    )
  )
}

#' A replicate part skips its integrity record and digest validation. The
#' stacked sample gets both.
#' @noRd
execute_continuation <- function(
  sample,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "none",
  replicate_part = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (!replicate_part) {
    sample <- normalize_extracted_replicate(sample)
  }
  design <- get_design(sample)
  executed <- get_stages_executed(sample)
  stages <- schedule$stages
  frames <- schedule_frames(schedule)

  parent_meta <- attr(sample, "metadata")
  phase_link_vars <- phase_link_vars_of(parent_meta$prev_phase)

  current_sample <- as.data.frame(sample)
  empty_parents <- list()
  empty_pools <- list()
  prn_record <- parent_meta$prn_record
  # A valid assignment needs both its record and `.panel`.
  has_record <- !is_null(parent_meta$panel_assignment)
  has_column <- ".panel" %in% names(current_sample)

  # A continuation cannot replace a frozen panel assignment.
  if (!is_null(panels) && (has_record || has_column)) {
    abort_samplyr(
      c(
        "{.arg panels} cannot be declared on a sample that already carries a
         panel assignment.",
        "x" = "Panels are assigned once and carried forward by later
               stages.",
        "i" = "Continue without {.arg panels} to keep the assignment
               recorded with the master draw."
      ),
      class = "samplyr_error_panels_already_assigned",
      call = call
    )
  }

  # Refuse incomplete inherited assignments.
  if (!identical(has_record, has_column)) {
    abort_samplyr(
      c(
        "This sample's panel assignment is incomplete.",
        "x" = if (has_record) {
          "It carries an assignment record but no {.field .panel} column."
        } else {
          "It carries a {.field .panel} column but no assignment record."
        },
        "i" = "The record holds the pools, blocks and quotas an occasion is
               computed from, and {.field .panel} says which panel each unit
               is in. One without the other can be neither activated nor
               replayed.",
        "i" = "Design columns are removed by modifying a sample after it was
               executed. Continue the sample {.fn execute} returned."
      ),
      class = "samplyr_error_panel_assignment_incomplete",
      call = call
    )
  }
  # A partial execution folded each row's previous-phase weight into
  # `.weight`. It is taken out again, so later stages compound each row's
  # own, as one call does.
  phase1 <- parent_meta$prev_phase$sample
  phase_row <- if (is_tbl_sample(phase1)) phase_row_column(phase1)
  unfold <- !is_null(phase_row) && phase_row %in% names(current_sample)
  if (unfold) {
    phase_weight <- phase1$.weight[current_sample[[phase_row]]]
    current_sample$.weight <- current_sample$.weight / phase_weight
    current_sample$._prev_phase_weight <- phase_weight
  }
  last_executed_stage <- max(executed)
  previous_stage_idx <- last_executed_stage
  all_prior_cluster_vars <- collect_ancestor_cluster_vars(design, stages[1])

  collect_trace <- !identical(frame_digest, "none")
  stage_traces <- if (collect_trace) vector("list", length(stages)) else NULL
  stage_used_frames <- if (collect_trace) {
    vector("list", length(stages))
  } else {
    NULL
  }
  input_frames_used <- if (collect_trace) {
    vector("list", length(stages))
  } else {
    NULL
  }

  for (i in seq_along(stages)) {
    stage_idx <- stages[i]
    frame <- frames[[i]]
    stage_spec <- design$stages[[stage_idx]]
    prev_stage_for_frame <- design$stages[[previous_stage_idx]]

    # The previous phase's sample, given again to continue a later phase,
    # carries the row positions and hit numbers its first stages read.
    if (stage_reads_phase1(frame, parent_meta$prev_phase)) {
      frame <- with_phase_carried_columns(frame)
    }
    # Avoid collisions with inherited sample metadata. A listing derived
    # from the sample keeps the draws it was listed under, and a phase its
    # carried columns.
    internal <- setdiff(
      samplyr_internal_cols(frame),
      c(
        grep("^\\.draw_\\d+$", names(current_sample), value = TRUE),
        grep("^\\.phase[0-9]+_(row|draw_[0-9]+)$", names(frame), value = TRUE)
      )
    )
    if (length(internal) > 0L) {
      frame <- frame[, setdiff(names(frame), internal), drop = FALSE]
    }
    if (unfold && phase_row %in% names(frame)) {
      frame$._prev_phase_weight <- phase1$.weight[frame[[phase_row]]]
    }
    if (collect_trace) {
      input_frames_used[[i]] <- frame
    }

    is_final_stage_of_execution <- (i == length(stages))
    is_final_stage_of_design <- (stage_idx == length(design$stages))
    is_final_stage <- is_final_stage_of_execution || is_final_stage_of_design

    hits_listed <- stage_frame_lists_hits(
      design,
      stage_idx,
      frame,
      parent_meta$prev_phase$sample
    )
    entry <- schedule$entries[[i]]
    linked <- link_stage_frame(
      frame,
      current_sample,
      design = design,
      stage_idx = stage_idx,
      frame_index = entry$frame_index,
      frame_label = entry$frame_label,
      phase_link_vars = phase_link_vars
    )
    frame <- linked$frame
    empty_parents <- add_empty_parents(
      empty_parents,
      stage_idx,
      linked$empty_parents,
      linked$empty_rows
    )

    step <- execute_single_stage(
      frame = frame,
      stage_spec = stage_spec,
      stage_num = stage_idx,
      previous_sample = current_sample,
      previous_stage_spec = prev_stage_for_frame,
      is_final_stage = is_final_stage,
      all_prior_cluster_vars = all_prior_cluster_vars,
      parent_levels = ancestor_cluster_levels(design, stage_idx),
      inherited_strata = collect_ancestor_strata_vars(design, stage_idx),
      trace_mode = frame_digest
    )
    empty_pools <- add_empty_pools(
      empty_pools,
      stage_idx,
      step$empty_pools,
      current_sample
    )
    current_sample <- step$sample
    prn_record <- add_prn_record(
      prn_record,
      prn_record_entry(
        design,
        stage_idx,
        current_sample,
        executed = TRUE,
        hits_listed = hits_listed
      )
    )
    if (collect_trace) {
      stage_traces[[i]] <- step$trace
      stage_used_frames[[i]] <- step$frame
    }

    # See `execute_design()`. An empty stage ends the selection.
    if (nrow(current_sample) == 0) {
      break
    }

    if (!is_null(stage_spec$clusters)) {
      all_prior_cluster_vars <- unique(c(
        all_prior_cluster_vars,
        stage_spec$clusters$vars
      ))
    }
    previous_stage_idx <- stage_idx
  }

  panel_assignment <- parent_meta$panel_assignment
  inherited_empty <- parent_meta$empty_parents
  if (!is_null(panels) && nrow(current_sample) > 0) {
    assignment_stage <- panels$stage %||% c(executed, stages)[1]
    check_cohort_stages(
      panels,
      design,
      assignment_stage,
      c(executed, stages),
      call = call
    )
    context <- panel_assignment_context(
      design,
      assignment_stage,
      current_sample,
      call = call
    )
    # See `execute_design()`: a unit whose later stages found nothing is
    # still a unit of its panel.
    gone <- vanished_assignment_units(
      c(inherited_empty, empty_parents),
      current_sample,
      context
    )
    units <- if (nrow(gone) > 0L) {
      vctrs::vec_rbind(current_sample, gone)
    } else {
      current_sample
    }
    assigned <- assign_panels(units, panels, context, call = call)
    current_sample <- if (nrow(gone) > 0L) {
      vctrs::vec_slice(assigned$sample, seq_len(nrow(current_sample)))
    } else {
      assigned$sample
    }
    inherited_empty <- panel_empty_parents(
      inherited_empty,
      assigned$sample,
      context$key_vars
    )
    empty_parents <- panel_empty_parents(
      empty_parents,
      assigned$sample,
      context$key_vars
    )
    panel_assignment <- assigned$record
  }

  if ("._prev_phase_weight" %in% names(current_sample)) {
    current_sample$.weight <- current_sample$.weight *
      current_sample$._prev_phase_weight
    current_sample$._prev_phase_weight <- NULL
    check_compound_weights(current_sample$.weight)
  }

  digest <- NULL
  if (!identical(frame_digest, "none")) {
    # Extend only a digest that still describes its sample.
    prior <- get_frame_digest(sample)
    if (!is_null(prior) && !identical(prior$status, "invalidated")) {
      digest <- tryCatch(
        merge_continuation_digest(
          prior,
          design,
          stages,
          stage_traces = stage_traces,
          stage_frames = stage_used_frames,
          input_frames = input_frames_used,
          # One occasion's draw is a part of its master, whose completed
          # rows are numbered when the occasions are bound.
          sample = if (!isTRUE(parent_meta$cohort_view)) current_sample
        ),
        error = function(e) {
          cli_warn(
            c(
              "The frame digest could not be extended for this
             continuation.",
              "i" = conditionMessage(e)
            ),
            class = "samplyr_warning_digest_unavailable"
          )
          NULL
        }
      )
    }
  }

  result <- new_tbl_sample(
    data = current_sample,
    design = design,
    stages_executed = c(executed, stages),
    seed = seed,
    metadata = list(
      n_selected = nrow(current_sample),
      executed_at = Sys.time(),
      panels = panels$k %||% parent_meta$panels,
      panel_assignment = panel_assignment,
      frame_digest = digest,
      continued_from = continuation_parent_record(sample),
      # Preserve the earlier phase link across stage continuation.
      prev_phase = parent_meta$prev_phase,
      execution_environment = execution_environment,
      integrity = if (!replicate_part) {
        sample_integrity_record(current_sample, design, c(executed, stages))
      },
      frame_schedule = schedule_record(schedule),
      empty_parents = c(inherited_empty, empty_parents),
      # A parent without the record leaves it unknown.
      empty_pools = if (!is_null(parent_meta$empty_pools)) {
        c(parent_meta$empty_pools, empty_pools)
      },
      prn_record = prn_record,
      # The settlement carries over, but the call that settled replays it.
      reserve_settlement = if (!is_null(parent_meta$reserve_settlement)) {
        utils::modifyList(parent_meta$reserve_settlement, list(carried = TRUE))
      }
    )
  )
  inform_prn_repeated_parent(result)
  result
}

#' The call a continuation continued, as its receipt needs it
#'
#' The parent's metadata, plus what a chained receipt needs to replay that call
#' and the metadata does not hold: the seed and stages are attributes of the
#' parent, which the continuation replaces, and whether the parent was modified
#' decides whether replaying it can rebuild what was continued.
#' @noRd
continuation_parent_record <- function(sample) {
  record <- attr(sample, "metadata") %||% list()
  record$seed <- attr(sample, "seed")
  record$stages_executed <- get_stages_executed(sample)
  status <- sample_realization_status(sample)
  record$realization_modified <- !status$ok
  record$realization_changes <- union(status$mods, status$inherited)
  if (!sample_order_intact(sample)) {
    record$reordered <- TRUE
  }
  record
}

#' Phase number of a sample (1 + length of its prev_phase chain)
#' @noRd
sample_phase_number <- function(x) {
  n <- 1L
  prev <- attr(x, "metadata")$prev_phase
  while (is.list(prev) && is_tbl_sample(prev$sample)) {
    n <- n + 1L
    prev <- attr(prev$sample, "metadata")$prev_phase
  }
  n
}

#' Replicate ids of a stacked sample that have zero rows
#'
#' Empty replicates leave no rows in the stacked data, so they are
#' invisible to the .replicate column. They are recovered from the
#' per-replicate row counts recorded at execution
#' (metadata$replicate_rows), with metadata$reps as a fallback for
#' samples that predate replicate_rows.
#' @noRd
find_empty_replicates <- function(sample) {
  meta <- attr(sample, "metadata")
  counts <- meta$replicate_rows
  if (!is_null(counts) && !is_null(names(counts))) {
    return(names(counts)[counts == 0L])
  }
  reps <- meta$reps
  if (is_null(reps) || !".replicate" %in% names(sample)) {
    return(character(0))
  }
  present <- unique(sample$.replicate)
  if (length(present) < reps) {
    return(as.character(setdiff(seq_len(reps), present)))
  }
  character(0)
}

#' Refuse a sample whose rows do not all name their replicate
#'
#' The replicate loop would give a row without a replicate to every
#' replicate.
#' @noRd
check_replicate_ids <- function(x, role, call = caller_env()) {
  if (!".replicate" %in% names(x) || !anyNA(x$.replicate)) {
    return(invisible(NULL))
  }
  n_missing <- sum(is.na(x$.replicate))
  abort_samplyr(
    c(
      "The {role} sample has {n_missing} row{?s} with a missing
       {.field .replicate}.",
      "i" = "Each row of a replicated sample must name the replicate that
             drew it."
    ),
    class = "samplyr_error_replicated_sample_unsupported",
    call = call
  )
}

#' Check that a tbl_sample entering execution has no empty replicates
#'
#' A verified single-replicate extraction (filter(.replicate == r) of a
#' complete nonempty replicate) is a standalone sample. Empty siblings
#' recorded in the parent metadata are irrelevant to it.
#' @noRd
check_no_empty_replicates <- function(x, blocked, call = caller_env()) {
  if (identical(sample_modifications(x), "rows") && is_complete_replicate(x)) {
    return(invisible(NULL))
  }
  empty_reps <- find_empty_replicates(x)
  if (length(empty_reps) > 0) {
    abort_empty_replicate(x, empty_reps, blocked = blocked, call = call)
  }
  invisible(NULL)
}

#' Abort when empty replicates block further execution
#'
#' A replicate with zero rows (an accepted empty realization under
#' on_empty = "warn"/"silent") cannot serve as the frame for a later
#' phase or as the basis for continuing later stages. Without this
#' check the replicate loop, which reads replicate ids from the data,
#' would silently skip empty replicates and condition all downstream
#' results on nonempty realizations. The error names the replicates,
#' phase, and random-size method(s) so the failure is traceable to the
#' design, and warns against dropping empty replicates for the same
#' conditioning reason.
#' @noRd
abort_empty_replicate <- function(
  sample,
  r,
  blocked = c("phase", "stages"),
  call = caller_env()
) {
  blocked <- with_error_class(
    rlang::arg_match(blocked),
    "samplyr_error_internal"
  )
  design <- get_design(sample)
  stages_exec <- get_stages_executed(sample)
  rs_methods <- unique(unlist(lapply(stages_exec, function(i) {
    spec <- design$stages[[i]]$draw_spec
    if (is_random_size_method(spec)) {
      spec$method
    } else {
      NULL
    }
  })))
  phase <- sample_phase_number(sample)
  title <- design$title

  if (blocked == "phase") {
    header <- "Replicate{cli::qty(r)}{?s} {r} of the phase-{phase} sample {cli::qty(r)}{?is/are} empty, so phase {phase + 1L} cannot be executed."
    blocked_txt <- paste0("phase-", phase + 1L, " execution")
  } else {
    header <- "Replicate{cli::qty(r)}{?s} {r} {cli::qty(r)}{?is/are} empty, so the remaining stages cannot be executed."
    blocked_txt <- "continuing the remaining stages"
  }

  method_bullet <- if (length(rs_methods) > 0) {
    c(
      "i" = "Empty realizations are possible under random-size method{?s} {.val {rs_methods}}."
    )
  } else {
    c(
      "i" = "Empty realizations are possible under Bernoulli and Poisson sampling."
    )
  }

  abort_samplyr(
    c(
      header,
      if (!is_null(title)) c("i" = "Design: {.val {title}}."),
      method_bullet,
      "i" = "Increase the expected sample size, use a fixed-size method, or handle empty replicates explicitly before {blocked_txt}.",
      "i" = "Dropping empty replicates conditions results on nonempty realizations, which can bias simulation summaries."
    ),
    class = "samplyr_error_empty_phase_replicate",
    call = call
  )
}

#' Stack the per-replicate results of one execution
#'
#' One `vctrs::vec_rbind()` pass, which `rbind()` made quadratic in the
#' number of replicates through factor reassignment. It follows `rbind()`
#' on data frames: blocks with no rows are ignored, since a replicate that
#' ended at an earlier stage lacks the later stages' columns, and when
#' every block is empty the first one is returned. Nonempty blocks come
#' from one frame and design, so a column mismatch among them is refused
#' rather than filled with `NA`.
#' @noRd
stack_replicates <- function(results) {
  if (length(results) == 0L) {
    return(NULL)
  }
  filled <- results[vapply(results, nrow, integer(1)) > 0L]
  if (length(filled) == 0L) {
    return(results[[1]])
  }
  cols <- names(filled[[1]])
  same <- vapply(
    filled,
    function(df) length(df) == length(cols) && all(names(df) %in% cols),
    logical(1)
  )
  if (!all(same)) {
    abort_samplyr(
      "Internal error: replicate results have different columns.",
      call = NULL,
      class = "samplyr_error_internal"
    )
  }
  stacked <- vctrs::vec_rbind(!!!filled)
  # vctrs drops the dimension names of matrix columns. The blocks come from
  # one frame, so give back the names they share.
  for (col in cols) {
    first <- dimnames(filled[[1]][[col]])
    if (!is.array(stacked[[col]]) || is_null(first)) {
      next
    }
    blocks <- lapply(filled, function(df) dimnames(df[[col]]))
    if (!all(vapply(blocks, function(d) identical(d[-1L], first[-1L]), TRUE))) {
      next
    }
    rows <- lapply(blocks, function(d) d[[1L]])
    if (any(vapply(rows, is_null, TRUE))) {
      rows <- list(NULL)
    }
    values <- stacked[[col]]
    dimnames(values) <- c(list(unlist(rows)), first[-1L])
    stacked[[col]] <- values
  }
  stacked
}

#' Row locations of each replicate in its stack, in replicate order
#' @noRd
replicate_blocks <- function(results) {
  sizes <- vapply(results, nrow, integer(1))
  starts <- cumsum(sizes) - sizes + 1L
  lapply(seq_along(sizes), function(k) {
    seq.int(starts[[k]], length.out = sizes[[k]])
  })
}

#' Seeds for the replicates of one execution
#'
#' Consecutive seeds do not give independent first draws in R: a start taken
#' from one uniform, as a systematic stage takes it, coincided across seeds
#' `s, s + 1, ...` measurably less often than chance, so replicates seeded
#' that way were negatively correlated. The seeds are drawn from `seed`
#' instead and recorded, so each replicate can still be rerun alone.
#' @return An integer vector of `reps` distinct seeds, or NULL without a seed.
#' @noRd
replicate_seed_values <- function(seed, reps) {
  if (is_null(seed)) {
    return(NULL)
  }
  withr::with_seed(seed, sample.int(.Machine$integer.max, reps))
}

#' A linked draw restarted from the seed of the draw it extends
#'
#' A continuation or a new phase run with the seed its input sample recorded
#' starts the random stream where that draw started, so the two selections
#' are not independent. Only draws that read the stream count, in both
#' calls: a stage on permanent random numbers, or one whose units all have
#' weight 1, reads none. Replicated runs compare too, since both calls draw
#' their replicate seeds from the same `seed`.
#' @noRd
warn_reused_stage_seed <- function(result, seed, linked, stages, call) {
  if (is_null(seed) || nrow(result) == 0L) {
    return(invisible(NULL))
  }
  earlier <- Filter(
    function(s) {
      identical(attr(s, "seed"), as.integer(seed)) &&
        any(stages_read_stream(s, sample_last_call_stages(s)))
    },
    Filter(is_tbl_sample, linked)
  )
  if (length(earlier) == 0L || !any(stages_read_stream(result, stages))) {
    return(invisible(NULL))
  }
  cli_warn(
    c(
      "This draw restarts the random stream of the sample it extends.",
      "x" = "Seed {.val {seed}} is the seed that sample recorded, so the two
             selections are not independent and the chances in the weights
             may not be the chances of the draw.",
      "i" = "Give each call its own seed. Distinct seeds are not evidence of
             independence. This check detects one recorded mistake and
             nothing more."
    ),
    class = "samplyr_warning_stage_seed_reused",
    call = call
  )
  invisible(NULL)
}

#' The stages a sample's own execute() call ran, without those of the
#' sample it continued
#' @noRd
sample_last_call_stages <- function(sample) {
  setdiff(
    get_stages_executed(sample),
    attr(sample, "metadata")$continued_from$stages_executed
  )
}

#' Whether each stage drew from the random stream: not on permanent random
#' numbers, and with a unit of weight other than 1 in the sample
#' @noRd
stages_read_stream <- function(sample, stages) {
  df <- as.data.frame(sample)
  design <- get_design(sample)
  vapply(
    stages,
    function(k) {
      w <- df[[paste0(".weight_", k)]]
      is_null(design$stages[[k]]$draw_spec$prn) &&
        !is_null(w) &&
        any(abs(w - 1) > sqrt(.Machine$double.eps), na.rm = TRUE)
    },
    logical(1)
  )
}

#' Do replicates that share an earlier phase still vary with every selection?
#'
#' Only a proof that the phase could select nothing else counts. Any other
#' shared phase leaves its variance out of random groups.
#' @noRd
shares_no_random_phase <- function(prev_phase) {
  is_null(prev_phase) ||
    (is_tbl_sample(prev_phase$sample) &&
      phase1_is_fixed_one_unit(prev_phase$sample))
}

#' Were the source's replicates independent at every stage and phase?
#'
#' A continuation or a later phase runs each source replicate on, so its
#' result is complete when the source was. An empty source replicate cannot
#' be dropped on the way: `check_no_empty_replicates()` refuses it first.
#' @noRd
replicates_carried <- function(source) {
  isTRUE(attr(source, "metadata")$replicates_complete)
}

#' @noRd
execute_replicated_continuation <- function(
  sample,
  schedule,
  seed,
  panels,
  execution_environment,
  frame_digest = "none",
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (!is_null(panels)) {
    abort_samplyr(
      "{.arg panels} cannot be used with a replicated sample.",
      call = call,
      class = "samplyr_error_replicated_sample_unsupported"
    )
  }

  rep_ids <- sort(unique(sample$.replicate))
  results <- vector("list", length(rep_ids))
  inherited_empty <- attr(sample, "metadata")$empty_parents
  empty_parents <- inherited_empty
  inherited_pools <- attr(sample, "metadata")$empty_pools
  empty_pools <- inherited_pools
  rep_seeds <- replicate_seed_values(seed, length(rep_ids))
  rep_rows <- replicate_row_locations(sample$.replicate, rep_ids)

  for (i in seq_along(rep_ids)) {
    r <- rep_ids[i]
    rep_sample <- sample[rep_rows[[i]], ]
    rep_sample$.replicate <- NULL

    # Restore the sample class after subsetting.
    rep_sample <- new_tbl_sample(
      data = rep_sample,
      design = get_design(sample),
      stages_executed = get_stages_executed(sample),
      seed = attr(sample, "seed"),
      metadata = attr(sample, "metadata")
    )

    rep_seed <- rep_seeds[i]

    run_one <- function() {
      rlang::local_error_call(caller_env())
      execute_continuation(
        rep_sample,
        schedule,
        rep_seed,
        panels = NULL,
        execution_environment = execution_environment,
        replicate_part = TRUE
      )
    }

    result <- tag_replicate_events(
      if (!is_null(rep_seed)) {
        withr::with_seed(rep_seed, run_one())
      } else {
        run_one()
      },
      replicate = r
    )

    added <- attr(result, "metadata")$empty_parents
    added <- added[setdiff(seq_along(added), seq_along(inherited_empty))]
    empty_parents <- c(empty_parents, tag_empty_parents(added, r))
    empty_pools <- carry_empty_pools(
      empty_pools,
      attr(result, "metadata")$empty_pools,
      inherited_pools,
      r
    )
    df <- as.data.frame(result)
    df$.replicate <- rep.int(r, nrow(df))
    results[[i]] <- df
  }

  combined <- stack_replicates(results)
  combined$.sample_id <- seq_len(nrow(combined))

  # Derive metadata from inputs.
  the_design <- get_design(sample)
  already_executed <- get_stages_executed(sample)
  cont_stages <- schedule$stages

  # Continued stages are replicate-specific.
  digest <- NULL
  if (!identical(frame_digest, "none")) {
    prior <- get_frame_digest(sample)
    if (!is_null(prior) && !identical(prior$status, "invalidated")) {
      digest <- prior
      digest$status <- "partial"
    }
  }

  new_tbl_sample(
    data = combined,
    design = the_design,
    stages_executed = c(already_executed, cont_stages),
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      frame_digest = digest,
      reps = length(rep_ids),
      replicate_seeds = rep_seeds,
      replicate_rows = setNames(
        vapply(results, nrow, integer(1)),
        as.character(rep_ids)
      ),
      continued_from = continuation_parent_record(sample),
      prev_phase = attr(sample, "metadata")$prev_phase,
      replicates_complete = replicates_carried(sample),
      execution_environment = execution_environment,
      frame_schedule = schedule_record(schedule),
      empty_parents = empty_parents,
      empty_pools = empty_pools,
      prn_record = sample_prn_record(sample),
      integrity = {
        integrity <- sample_integrity_record(
          combined,
          the_design,
          c(already_executed, cont_stages)
        )
        integrity$replicate_hashes <- replicate_integrity_hashes(
          combined,
          integrity$cols,
          rep_ids,
          rows = replicate_blocks(results)
        )
        integrity
      }
    )
  )
}

#' One replicate's slice of a replicated previous-phase sample
#'
#' Restores the `tbl_sample` class so `prepare_multiphase_frame()` recognizes
#' it as a phase rather than an ordinary frame.
#' @noRd
replicate_phase_source <- function(source_sample, rows) {
  sub <- source_sample[rows, ]
  sub$.replicate <- NULL
  new_tbl_sample(
    data = sub,
    design = get_design(source_sample),
    stages_executed = get_stages_executed(source_sample),
    seed = attr(source_sample, "seed"),
    metadata = attr(source_sample, "metadata")
  )
}

#' Execute a design on replicated multi-phase frame(s)
#'
#' When one or more replicated tbl_samples are passed as frames to a new
#' sampling_design, each replicate must be sampled independently. Non-replicated
#' frames are left unchanged across replicates.
#' @noRd
execute_replicated_multiphase <- function(
  design,
  schedule,
  seed,
  execution_environment,
  call = caller_env()
) {
  # Repeated schedule entries alias one previous phase.
  supplied <- vector("list", schedule$n_supplied)
  for (entry in schedule$entries) {
    supplied[[entry$frame_index]] <- entry$frame
  }
  source_sample <- supplied[[1]]

  rep_ids <- sort(unique(source_sample$.replicate))

  # Validate all replicate phase keys before drawing.
  rep_rows <- replicate_row_locations(source_sample$.replicate, rep_ids)
  replicate_frames <- lapply(rep_rows, function(rows) {
    replicate_phase_source(source_sample, rows)
  })
  prev_design <- get_design(source_sample)
  phase_link_vars <- phase_link_vars_of(list(
    design = prev_design,
    stages = get_stages_executed(source_sample),
    sample = source_sample
  ))
  for (i in seq_along(rep_ids)) {
    rep_supplied <- supplied
    rep_supplied[[1]] <- replicate_frames[[i]]
    check_phase_key_invariance(
      schedule_swap_frames(schedule, rep_supplied),
      design,
      phase_link_vars,
      list(
        design = prev_design,
        stages = get_stages_executed(source_sample),
        sample = replicate_frames[[i]]
      ),
      call = call
    )
  }

  results <- vector("list", length(rep_ids))
  empty_parents <- list()
  empty_pools <- list()
  rep_seeds <- replicate_seed_values(seed, length(rep_ids))

  for (i in seq_along(rep_ids)) {
    r <- rep_ids[i]

    # Remap this validated subset to each scheduled stage.
    rep_frames <- supplied
    rep_frames[[1]] <- replicate_frames[[i]]

    rep_seed <- rep_seeds[i]

    run_one <- function() {
      execute_design(
        design,
        schedule_swap_frames(schedule, rep_frames),
        rep_seed,
        panels = NULL,
        execution_environment = execution_environment,
        frame_digest = "none",
        replicate_part = TRUE
      )
    }

    result <- tag_replicate_events(
      if (!is_null(rep_seed)) {
        withr::with_seed(rep_seed, run_one())
      } else {
        run_one()
      },
      replicate = r
    )

    empty_parents <- c(
      empty_parents,
      tag_empty_parents(attr(result, "metadata")$empty_parents, r)
    )
    empty_pools <- carry_empty_pools(
      empty_pools,
      attr(result, "metadata")$empty_pools,
      list(),
      r
    )
    df <- as.data.frame(result)
    df$.replicate <- rep.int(r, nrow(df))
    results[[i]] <- df
  }

  combined <- stack_replicates(results)
  combined$.sample_id <- seq_len(nrow(combined))

  the_stages <- schedule$stages

  new_tbl_sample(
    data = combined,
    design = design,
    stages_executed = the_stages,
    seed = seed,
    metadata = list(
      n_selected = nrow(combined),
      executed_at = Sys.time(),
      reps = length(rep_ids),
      replicate_seeds = rep_seeds,
      replicate_rows = setNames(
        vapply(results, nrow, integer(1)),
        as.character(rep_ids)
      ),
      # Retain the complete replicated parent phase.
      prev_phase = list(
        design = get_design(source_sample),
        stages = get_stages_executed(source_sample),
        sample = source_sample
      ),
      replicates_complete = replicates_carried(source_sample),
      execution_environment = execution_environment,
      frame_schedule = schedule_record(schedule),
      empty_parents = empty_parents,
      empty_pools = empty_pools,
      integrity = {
        integrity <- sample_integrity_record(combined, design, the_stages)
        integrity$replicate_hashes <- replicate_integrity_hashes(
          combined,
          integrity$cols,
          rep_ids,
          rows = replicate_blocks(results)
        )
        integrity
      }
    )
  )
}

#' Run one stage and label anything it reports with the stage index
#'
#' A thin wrapper so the stage body stays one expression. Selection leaves
#' signal per-pool diagnostics that only make sense aggregated, and this is the
#' innermost frame that knows which stage they came from.
#' @noRd
execute_single_stage <- function(
  frame,
  stage_spec,
  stage_num,
  previous_sample,
  previous_stage_spec = NULL,
  is_final_stage = FALSE,
  all_prior_cluster_vars = character(0),
  parent_levels = list(),
  inherited_strata = character(0),
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  call <- caller_env()
  collect_stage_events(
    # sondage refuses a registered method's invalid sample (a unit of chance
    # zero, a certainty unit left out, a stratum off its take), and the
    # refusal reaches the caller as samplyr's.
    tryCatch(
      execute_single_stage_impl(
        frame = frame,
        stage_spec = stage_spec,
        stage_num = stage_num,
        previous_sample = previous_sample,
        previous_stage_spec = previous_stage_spec,
        is_final_stage = is_final_stage,
        all_prior_cluster_vars = all_prior_cluster_vars,
        parent_levels = parent_levels,
        inherited_strata = inherited_strata,
        trace_mode = trace_mode
      ),
      sondage_error_invalid_sample = function(e) {
        abort_samplyr(
          c(
            "Stage {stage_num}'s registered method returned an invalid
             sample.",
            "x" = conditionMessage(e)
          ),
          class = "samplyr_error_method_failed",
          parent = e,
          call = call
        )
      }
    ),
    stage = stage_num,
    draw_spec = stage_spec$draw_spec
  )
}

#' @noRd
execute_single_stage_impl <- function(
  frame,
  stage_spec,
  stage_num,
  previous_sample,
  previous_stage_spec = NULL,
  is_final_stage = FALSE,
  all_prior_cluster_vars = character(0),
  parent_levels = list(),
  inherited_strata = character(0),
  trace_mode = "full"
) {
  rlang::local_error_call(caller_env())
  # Only stage 1 sees the same frame in every replicate.
  if (!is_null(previous_sample)) {
    local_replicate_memo_paused()
  }
  strata_spec <- stage_spec$strata
  cluster_spec <- stage_spec$clusters
  draw_spec <- stage_spec$draw_spec
  # The parent pools a lower stage runs in, none at stage 1.
  split_vars <- character(0)

  memo_call("frame_vars", validate_frame_vars, frame, stage_spec)

  stage_totals <- NULL
  if (!is_null(cluster_spec)) {
    if (
      !is_null(previous_stage_spec) && !is_null(previous_stage_spec$clusters)
    ) {
      full_parent_vars <- unique(c(
        all_prior_cluster_vars,
        previous_stage_spec$clusters$vars
      ))
      split_vars <- full_parent_vars

      if (!is_null(previous_sample)) {
        attach <- attach_draw_assignments(
          frame,
          previous_sample,
          full_parent_vars
        )
        frame <- attach$frame
        split_vars <- attach$split_vars
      }

      split <- split_row_indices(frame, split_vars)
      indices_list <- split$indices
      # Qualify events by the parent cluster.
      parent_labels <- path_labels(split$key_df, split_vars, parent_levels)
      if (!is_null(strata_spec)) {
        strata_spec$label_vars <- setdiff(strata_spec$vars, split_vars)
        strata_spec$inherited_vars <- intersect(
          strata_spec$vars,
          inherited_strata
        )
      }
      # One check over all parents instead of one per parent.
      check_invariants <- !cluster_invariants_hold(
        frame,
        split_vars,
        cluster_spec$vars,
        strata_spec$vars,
        draw_spec
      )

      read_parent <- parent_table_reader(
        draw_spec,
        strata_spec,
        frame,
        split_vars
      )
      results_list <- lapply(seq_along(indices_list), function(i) {
        data <- frame[indices_list[[i]], , drop = FALSE]
        # The rows of the stage's tables that can name this parent.
        spec <- read_parent(data)
        qualify_pool_events(
          sample_clusters(
            data,
            spec$strata,
            cluster_spec,
            # Execution and previews resolve the same per-parent take.
            resolve_parent_draw_spec(spec$draw, data),
            trace_mode = trace_mode,
            check_invariants = check_invariants
          ),
          parent_labels[[i]]
        )
      })
      result <- bind_rows(lapply(results_list, function(r) r$sample))
      if (nrow(result) > 0) {
        result$.sample_id <- seq_len(nrow(result))
      }
      stage_trace <- if (identical(trace_mode, "none")) {
        NULL
      } else {
        trace_split(
          by = split_vars,
          groups = lapply(seq_along(indices_list), function(i) {
            trace_group(
              key = split$keys[[i]],
              keys = NULL,
              rows = indices_list[[i]],
              node = results_list[[i]]$trace
            )
          })
        )
      }
    } else {
      res <- sample_clusters(
        frame,
        strata_spec,
        cluster_spec,
        draw_spec,
        trace_mode = trace_mode
      )
      result <- res$sample
      stage_trace <- res$trace
    }

    stage_totals <- stage_pool_totals(
      frame,
      split_vars,
      strata_spec$vars,
      cluster_spec$vars,
      nrow(result)
    )
    if (!is_final_stage) {
      result <- unit_phase_weight(
        result,
        frame,
        unique(c(
          intersect(all_prior_cluster_vars, names(frame)),
          cluster_spec$vars
        ))
      )
    }
    if (is_final_stage) {
      cluster_vars <- cluster_spec$vars
      draw_k_cols <- grep("^\\.draw_\\d+$", names(result), value = TRUE)
      draw_k_cols <- intersect(draw_k_cols, names(frame))
      ancestor_in_frame <- intersect(all_prior_cluster_vars, names(frame))
      by_vars <- unique(c(ancestor_in_frame, cluster_vars, draw_k_cols))
      join_cols <- c(by_vars, ".weight", ".fpc", ".sample_id")
      if (".draw" %in% names(result)) {
        join_cols <- c(join_cols, ".draw")
      }
      if (".certainty" %in% names(result)) {
        join_cols <- c(join_cols, ".certainty")
      }
      if (".reserve" %in% names(result)) {
        join_cols <- c(join_cols, ".reserve")
      }
      if (".zone" %in% names(result)) {
        join_cols <- c(join_cols, ".zone")
      }
      if (".variance_group" %in% names(result)) {
        join_cols <- c(join_cols, ".variance_group")
      }
      cluster_data <- result[, join_cols, drop = FALSE]
      result <- dplyr::inner_join(
        frame,
        cluster_data,
        by = by_vars,
        relationship = "many-to-many"
      )
    }
  } else if (
    !is_null(previous_stage_spec) && !is_null(previous_stage_spec$clusters)
  ) {
    full_parent_vars <- unique(c(
      all_prior_cluster_vars,
      previous_stage_spec$clusters$vars
    ))
    split_vars <- full_parent_vars

    if (!is_null(previous_sample)) {
      attach <- attach_draw_assignments(
        frame,
        previous_sample,
        full_parent_vars
      )
      frame <- attach$frame
      split_vars <- attach$split_vars
    }

    if (!is_null(strata_spec)) {
      strata_spec$label_vars <- setdiff(strata_spec$vars, split_vars)
      strata_spec$inherited_vars <- intersect(
        strata_spec$vars,
        inherited_strata
      )
    }
    res <- sample_within_clusters(
      frame,
      strata_spec,
      draw_spec,
      split_vars,
      trace_mode = trace_mode,
      levels = parent_levels
    )
    result <- res$sample
    stage_trace <- res$trace
  } else {
    res <- sample_units(
      frame,
      strata_spec,
      draw_spec,
      trace_mode = trace_mode
    )
    result <- res$sample
    stage_trace <- res$trace
  }
  if (is_null(stage_totals)) {
    stage_totals <- stage_pool_totals(
      frame,
      split_vars,
      strata_spec$vars,
      character(0),
      nrow(result)
    )
  }

  result$.stage <- rep.int(stage_num, nrow(result))
  check_selected_chances(result$.weight, stage_num, draw_spec$method)

  stage_weight_col <- paste0(".weight_", stage_num)
  result[[stage_weight_col]] <- result$.weight

  stage_fpc_col <- paste0(".fpc_", stage_num)
  result[[stage_fpc_col]] <- result$.fpc
  result$.fpc <- NULL

  if (".draw" %in% names(result)) {
    stage_draw_col <- paste0(".draw_", stage_num)
    result[[stage_draw_col]] <- result$.draw
    result$.draw <- NULL
  }

  if (".certainty" %in% names(result)) {
    stage_cert_col <- paste0(".certainty_", stage_num)
    result[[stage_cert_col]] <- result$.certainty
    result$.certainty <- NULL
  }

  if (".reserve" %in% names(result)) {
    result[[paste0(".reserve_", stage_num)]] <- result$.reserve
    result$.reserve <- NULL
  }

  if (".zone" %in% names(result)) {
    result[[paste0(".zone_", stage_num)]] <- result$.zone
    result$.zone <- NULL
  }

  if (".variance_group" %in% names(result)) {
    result[[paste0(".variance_group_", stage_num)]] <- result$.variance_group
    result$.variance_group <- NULL
  }

  if (!is_null(previous_sample) && ".weight" %in% names(previous_sample)) {
    result <- compound_stage_weights(
      result,
      previous_sample,
      parent_vars = all_prior_cluster_vars,
      call = rlang::current_env()
    )
    check_compound_weights(result$.weight)
  }

  # Keep sample IDs unique after cluster expansion.
  result$.sample_id <- seq_len(nrow(result))
  # Return the frame used by trace row indices.
  list(
    sample = result,
    trace = stage_trace,
    frame = frame,
    stage_totals = stage_totals,
    empty_pools = stage_empty_pools(
      frame,
      result,
      draw_spec,
      split_vars,
      strata_spec$vars,
      cluster_spec$vars
    )
  )
}

#' What one stage executed: its pools, the units in them, the units taken
#'
#' A lower stage runs once per selected parent, and each run reports only
#' the pools it capped. Summed over those runs, a stage where 2 of 40 EAs
#' ran short read as having exhausted everything it reached. These totals
#' come from the stage's own linked frame and result, so the census test
#' compares the whole stage. Pools are parent by stratum, units are rows or,
#' at a clustered stage, distinct clusters within their parent.
#' @noRd
stage_pool_totals <- function(
  frame,
  split_vars,
  strata_vars,
  cluster_vars,
  n_selected
) {
  sizes <- memo_call(
    "pool_sizes",
    stage_pool_sizes,
    frame,
    split_vars,
    strata_vars,
    cluster_vars
  )
  c(sizes, list(n_actual = n_selected))
}

#' @noRd
stage_pool_sizes <- function(frame, split_vars, strata_vars, cluster_vars) {
  distinct_rows <- function(vars) {
    if (length(vars) == 0L) {
      return(if (nrow(frame) > 0L) 1L else 0L)
    }
    length(unique_key_loc(frame, vars))
  }
  list(
    n_pools = distinct_rows(c(split_vars, strata_vars)),
    n_available = if (length(cluster_vars) > 0L) {
      distinct_rows(c(split_vars, cluster_vars))
    } else {
      nrow(frame)
    }
  )
}

#' Detect columns to carry forward from a previous stage
#' @noRd
find_carry_forward_cols <- function(previous_sample) {
  nms <- names(previous_sample)
  c(
    grep("^\\.weight_\\d+$", nms, value = TRUE),
    grep("^\\.draw_\\d+$", nms, value = TRUE),
    grep("^\\.fpc_\\d+$", nms, value = TRUE),
    grep("^\\.certainty_\\d+$", nms, value = TRUE),
    grep("^\\.reserve_\\d+$", nms, value = TRUE),
    grep("^\\.zone_\\d+$", nms, value = TRUE),
    grep("^\\.variance_group_\\d+$", nms, value = TRUE),
    intersect(".panel", nms),
    intersect("._prev_phase_weight", nms)
  )
}

#' Compound weights by joining on shared variables
#' @noRd
compound_by_join <- function(
  result,
  previous_sample,
  join_vars,
  carry_cols,
  call = caller_env()
) {
  carry_cols_to_select <- setdiff(carry_cols, join_vars)
  if ("._prev_phase_weight" %in% carry_cols_to_select) {
    check_phase_weight_per_parent(previous_sample, join_vars, call = call)
  }

  # Do not collide with a user `.prev_weight` column.
  prev_weight <- free_column_name(result, ".prev_weight")

  prev_data <- previous_sample |>
    distinct(across(all_of(join_vars)), .keep_all = TRUE) |>
    select(
      all_of(join_vars),
      all_of(carry_cols_to_select),
      all_of(".weight")
    )
  names(prev_data)[names(prev_data) == ".weight"] <- prev_weight

  n_before <- nrow(result)
  out <- left_join(result, prev_data, by = join_vars)

  # Every selected row must match one parent weight.
  if (nrow(out) != n_before || anyNA(out[[prev_weight]])) {
    abort_samplyr(
      c(
        "Stage weights could not be compounded onto every selected row.",
        "i" = "Joined on {.field {join_vars}}."
      ),
      call = NULL,
      class = "samplyr_error_internal"
    )
  }

  out[[".weight"]] <- out[[".weight"]] * out[[prev_weight]]
  out[[prev_weight]] <- NULL
  out
}

#' Compound weights by broadcasting first-row values
#' @noRd
compound_broadcast <- function(
  result,
  previous_sample,
  carry_cols,
  call = caller_env()
) {
  if ("._prev_phase_weight" %in% carry_cols) {
    check_phase_weight_per_parent(previous_sample, character(0), call = call)
  }
  for (col in carry_cols) {
    result[[col]] <- previous_sample[[col]][1]
  }
  result$.weight <- result$.weight * previous_sample$.weight[1]
  result
}

#' Compound current-stage weights with previous-stage weights
#' @noRd
compound_stage_weights <- function(
  result,
  previous_sample,
  parent_vars = character(0),
  call = caller_env()
) {
  carry_cols <- find_carry_forward_cols(previous_sample)
  # Avoid duplicate transient ancestry columns.
  if ("._prev_phase_weight" %in% names(result)) {
    carry_cols <- setdiff(carry_cols, "._prev_phase_weight")
  }

  # Use ancestry resolved by the stage transition.
  join_vars <- parent_vars
  prev_draw_cols <- grep("^\\.draw_\\d+$", names(previous_sample), value = TRUE)
  if (
    length(join_vars) > 0 &&
      length(prev_draw_cols) > 0 &&
      all(prev_draw_cols %in% names(result))
  ) {
    join_vars <- c(join_vars, prev_draw_cols)
  }

  if (length(join_vars) > 0) {
    compound_by_join(
      result,
      previous_sample,
      join_vars,
      carry_cols,
      call = call
    )
  } else {
    compound_broadcast(result, previous_sample, carry_cols, call = call)
  }
}

#' A sampled unit's previous-phase weight, or NA when its rows differ
#'
#' A stage that is not the last keeps one row per sampled unit. A next
#' stage drawn from the previous phase's rows reads each row's own weight
#' again. One drawn from a separate listing has only this value to go on.
#' @noRd
unit_phase_weight <- function(result, frame, unit_vars) {
  if (
    !all(c("._prev_phase_weight", unit_vars) %in% names(result)) ||
      !"._prev_phase_weight" %in% names(frame)
  ) {
    return(result)
  }
  rows <- unique(as.data.frame(frame)[c(unit_vars, "._prev_phase_weight")])
  mixed <- unique(rows[duplicated(rows[unit_vars]), unit_vars, drop = FALSE])
  if (nrow(mixed) > 0L) {
    hit <- vctrs::vec_in(result[unit_vars], mixed)
    result$._prev_phase_weight[hit] <- NA_real_
  }
  result
}

#' Refuse a stage frame that cannot give its rows their phase weight
#'
#' A stage drawn from the previous phase's sample gives each row the weight
#' of its own phase-1 row. A separate listing has no such link, so its rows
#' take the weight of the parent unit they were listed under. That is one
#' value only when the previous phase gave every row of the parent the same
#' weight.
#' @noRd
check_phase_weight_per_parent <- function(
  previous_sample,
  join_vars,
  call = caller_env()
) {
  keys <- unique(as.data.frame(previous_sample)[
    c(join_vars, "._prev_phase_weight")
  ])
  single <- !anyNA(keys$._prev_phase_weight) &&
    if (length(join_vars) > 0L) {
      !anyDuplicated(keys[join_vars])
    } else {
      nrow(keys) <= 1L
    }
  if (single) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "This stage's frame does not say which previous-phase row each of
       its rows comes from.",
      "x" = if (length(join_vars) > 0L) {
        "The previous phase gave rows of the same {.field {join_vars}}
         different weights, so a listed row has no single phase weight."
      } else {
        "The previous phase gave its rows different weights, so a listed
         row has no single phase weight."
      },
      "i" = "Draw the stage from the previous phase's sample, whose rows
             carry their own weight, or from a listing of units the previous
             phase weighted alike."
    ),
    class = "samplyr_error_phase_key_ambiguous",
    call = call
  )
}

#' @noRd
attach_draw_assignments <- function(
  frame,
  previous_sample,
  cluster_vars_prev,
  call = caller_env()
) {
  prev_draw_cols <- grep(
    "^\\.draw_\\d+$",
    names(previous_sample),
    value = TRUE
  )
  split_vars <- cluster_vars_prev
  if (length(prev_draw_cols) == 0) {
    return(list(frame = frame, split_vars = split_vars))
  }

  draw_assignments <- unique(
    previous_sample[, c(cluster_vars_prev, prev_draw_cols), drop = FALSE]
  )
  # A listing that names the draws gives each draw its own rows. Without
  # them, every draw of a unit samples all of its rows.
  given <- intersect(prev_draw_cols, names(frame))
  if (length(given) > 0L) {
    check_listed_draws(
      frame,
      draw_assignments,
      cluster_vars_prev,
      given,
      call = call
    )
  }

  # Do not collide with a user `.row_id` column.
  pos <- free_column_name(frame, ".row_id")
  frame[[pos]] <- seq_len(nrow(frame))
  frame <- dplyr::left_join(
    frame,
    draw_assignments,
    by = c(cluster_vars_prev, given),
    relationship = "many-to-many"
  )
  frame <- frame[order(frame[[pos]]), , drop = FALSE]
  frame[[pos]] <- NULL

  split_vars <- c(cluster_vars_prev, prev_draw_cols)
  list(frame = frame, split_vars = split_vars)
}

#' The draws a continuation's first listing names, checked without drawing
#'
#' `validate_frame()` runs the check `attach_draw_assignments()` makes at
#' selection, on the stage's effective frame.
#' @noRd
check_register_draws <- function(
  frame,
  previous_sample,
  design,
  stage_idx,
  call = caller_env()
) {
  parents <- collect_ancestor_cluster_vars(design, stage_idx)
  given <- intersect(
    grep("^\\.draw_\\d+$", names(previous_sample), value = TRUE),
    names(frame)
  )
  if (
    length(given) == 0L ||
      length(parents) == 0L ||
      !all(parents %in% names(frame))
  ) {
    return(invisible(NULL))
  }
  check_listed_draws(
    frame,
    unique(previous_sample[, c(parents, given), drop = FALSE]),
    parents,
    given,
    call = call
  )
}

#' Refuse a listing whose draws are not the draws of its units
#'
#' A row under a draw its unit did not have would be sampled as a draw of
#' its own. A unit listed under some of its draws only would leave the
#' others empty, although the unit is not.
#' @noRd
check_listed_draws <- function(
  frame,
  draw_assignments,
  cluster_vars,
  given,
  call = caller_env()
) {
  keys <- c(cluster_vars, given)
  listed <- vctrs::vec_unique(frame[keys])
  drawn <- vctrs::vec_unique(draw_assignments[keys])
  unknown <- vctrs::vec_slice(listed, !vctrs::vec_in(listed, drawn))
  if (nrow(unknown) > 0L) {
    abort_samplyr(
      c(
        "The listing names {nrow(unknown)} draw{?s} the previous stage did
         not make.",
        "x" = "Keyed on {.field {keys}}:
               {format_pool_sample(format_key_preview(unknown))}.",
        "i" = "Keep the {.field {given}} values the sample gave each unit."
      ),
      class = "samplyr_error_frame_draws",
      call = call
    )
  }
  in_listing <- vctrs::vec_in(drawn[cluster_vars], listed[cluster_vars])
  unlisted <- vctrs::vec_slice(
    drawn,
    in_listing & !vctrs::vec_in(drawn, listed)
  )
  if (nrow(unlisted) > 0L) {
    abort_samplyr(
      c(
        "{nrow(unlisted)} draw{?s} of a listed unit {?has/have} no rows in
         the listing.",
        "x" = "Keyed on {.field {keys}}:
               {format_pool_sample(format_key_preview(unlisted))}.",
        "i" = "A listing that keeps {.field {given}} lists every draw of a
               unit. Without {.field {given}}, it lists each unit once and
               every draw samples those rows."
      ),
      class = "samplyr_error_frame_draws",
      call = call
    )
  }
  invisible(NULL)
}

#' @noRd
prepare_multiphase_frame <- function(frame) {
  rlang::local_error_call(caller_env())
  if (!is_tbl_sample(frame)) {
    return(list(frame = frame, prev_phase = NULL))
  }
  check_weight_contract_execute(frame, "execute")
  check_reserve_settled(
    frame,
    "execute",
    action = "draw a new phase from",
    call = caller_env()
  )
  frame <- normalize_extracted_replicate(frame)

  prev_phase_sample <- frame
  prev_phase <- list(
    design = get_design(frame),
    stages = get_stages_executed(frame),
    sample = prev_phase_sample
  )

  frame$._prev_phase_weight <- frame$.weight
  row_col <- phase_row_column(frame)
  hits <- as.data.frame(frame)[names(phase_draw_columns(frame))]
  names(hits) <- phase_draw_columns(frame)

  internal <- samplyr_internal_cols(frame)
  frame[internal] <- NULL
  frame <- as.data.frame(frame)
  # Each phase-2 row keeps the position of the phase-1 row it came from,
  # and the hit it belongs to under a stage that can repeat a unit.
  frame[[row_col]] <- seq_len(nrow(frame))
  frame[names(hits)] <- hits

  list(frame = frame, prev_phase = prev_phase)
}

#' The generated columns of a sample, in column order
#'
#' Stripped from a sample reused as a frame, and guarded by
#' `dplyr_col_modify.tbl_sample()`.
#' @noRd
samplyr_internal_cols <- function(x) {
  names(x)[is_samplyr_column(names(x))]
}


#' @noRd
validate_design_complete <- function(design, call = rlang::caller_env()) {
  if (length(design$stages) == 0) {
    abort_samplyr(
      "Design has no stages defined",
      call = call,
      class = "samplyr_error_stage_incomplete"
    )
  }

  for (i in seq_along(design$stages)) {
    stage <- design$stages[[i]]
    if (is_null(stage$draw_spec)) {
      label <- stage$label %||% paste("Stage", i)
      abort_samplyr(
        "{.val {label}} is incomplete: missing {.fn draw}",
        call = call,
        class = "samplyr_error_stage_incomplete"
      )
    }
    if (identical(stage$draw_spec$method_probabilities, "unknown")) {
      abort_unknown_probabilities(stage$draw_spec$method, call = call)
    }
    validate_stored_draw_spec(stage, call = call)
  }
  check_design_stage_constraints(design$stages, call = call)
  invisible(TRUE)
}

#' Refuse a combination of stages no execution supports
#'
#' Shared by `execute()` and every route that resolves a design without
#' drawing, so none of them accepts a design `execute()` refuses.
#' @noRd
check_design_stage_constraints <- function(stages, call = rlang::caller_env()) {
  check_one_reserve_stage(stages, call = call)
  check_balanced_wr_stages(stages, call = call)

  balanced_stages <- which(vapply(
    stages,
    function(s) {
      is_balanced_method(s$draw_spec)
    },
    logical(1)
  ))
  if (length(balanced_stages) > 2) {
    abort_samplyr(
      c(
        "Balanced sampling ({.val balanced}) is supported for at most 2 stages.",
        "i" = "Found {.val balanced} at stages {balanced_stages}."
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  invisible(TRUE)
}

#' A balanced stage with replacement holds no sampling below it
#'
#' Two hits of one unit would draw the stage below independently, and the
#' variance of that case has no form here yet. A stage below that takes
#' every unit is the same under every hit.
#' @noRd
check_balanced_wr_stages <- function(stages, call = rlang::caller_env()) {
  for (i in seq_along(stages)) {
    if (!stages[[i]]$draw_spec$method %in% balanced_wr_methods) {
      next
    }
    below <- stages[seq_along(stages) > i]
    sampled <- !vapply(
      below,
      function(s) {
        design_takes_every_unit(s$draw_spec)
      },
      logical(1)
    )
    if (any(sampled)) {
      abort_samplyr(
        c(
          "Stage {i} is drawn with {.val {stages[[i]]$draw_spec$method}} and
           a stage below it samples.",
          "x" = "A unit can be hit several times, and the variance of
                 separate subsamples of one unit has no form here yet.",
          "i" = "Use the method at the last stage, or above stages that
                 take every unit with {.code draw(frac = 1)}.
                 {.val pps_chromy} draws a first stage with replacement
                 above sampled stages."
        ),
        class = "samplyr_error_draw_method_argument",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' @noRd
validate_stored_draw_spec <- function(stage, call = rlang::caller_env()) {
  draw_spec <- stage$draw_spec
  strata <- stage$strata
  if (!is_null(strata)) {
    alloc <- check_alloc_method(strata$alloc, call = call)
    aux <- Map(
      function(value, col, arg) {
        if (is_null(value)) {
          return(NULL)
        }
        coerce_aux_input(value, strata$vars, col, arg, call = call)
      },
      strata[c("variance", "cost", "cv", "importance")],
      c("var", "cost", "cv", "importance"),
      c("variance", "cost", "cv", "importance")
    )
    validate_stratify_args(
      alloc = alloc,
      variance = aux$variance,
      cost = aux$cost,
      cv = aux$cv,
      importance = aux$importance,
      power = strata$power,
      vars = strata$vars,
      call = call
    )
  }
  resolved_method <- resolve_draw_method(draw_spec$method, call = call)
  method <- resolved_method$method
  custom_spec <- resolved_method$custom_spec

  validate_draw_configuration(
    n = draw_spec$n,
    frac = draw_spec$frac,
    method = method,
    mos = draw_spec$mos,
    prn = draw_spec$prn,
    min_n = draw_spec$min_n,
    max_n = draw_spec$max_n,
    certainty_size = draw_spec$certainty_size,
    certainty_prop = draw_spec$certainty_prop,
    round = draw_spec$round,
    certainty_overflow = draw_spec$certainty_overflow,
    on_empty = draw_spec$on_empty,
    on_capped = draw_spec$on_capped %||% "warn",
    reserve = draw_spec$reserve,
    has_alloc = !is_null(stage$strata) && !is_null(stage$strata$alloc),
    alloc = stage$strata$alloc,
    strata_vars = stage$strata$vars,
    aux = draw_spec$aux,
    bounds = draw_spec$bounds,
    spread = draw_spec$spread,
    custom_spec = custom_spec,
    warn_ignored = FALSE,
    certainty_plan = draw_spec$certainty_plan,
    call = call
  )
  invisible(NULL)
}

#' @noRd
validate_frame_vars <- function(frame, stage_spec, call = rlang::caller_env()) {
  if (nrow(frame) == 0) {
    abort_samplyr(
      "Frame has 0 rows",
      call = call,
      class = "samplyr_error_frame_empty"
    )
  }

  # Share required-variable rules with the pre-RNG preflight.
  required_vars <- stage_required_vars(stage_spec)
  strata_vars <- stage_spec$strata$vars
  cluster_vars <- stage_spec$clusters$vars
  mos_var <- stage_spec$draw_spec$mos
  prn_var <- stage_spec$draw_spec$prn

  missing <- setdiff(required_vars, names(frame))
  if (length(missing) > 0) {
    abort_samplyr(
      c(
        "Required {cli::qty(length(missing))} variable{?s} not found in frame:",
        "x" = "{.val {missing}}"
      ),
      call = call,
      class = "samplyr_error_frame_missing_vars"
    )
  }

  if (!is_null(strata_vars)) {
    na_strata <- Filter(function(v) anyNA(frame[[v]]), strata_vars)
    if (length(na_strata) > 0) {
      abort_samplyr(
        "Stratification variable{?s} {.var {na_strata}} contain{?s/} NA values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
  }

  if (!is_null(cluster_vars)) {
    na_clusters <- Filter(function(v) anyNA(frame[[v]]), cluster_vars)
    if (length(na_clusters) > 0) {
      abort_samplyr(
        "Cluster variable{?s} {.var {na_clusters}} contain{?s/} NA values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
  }

  for (v in c(strata_vars, cluster_vars)) {
    check_key_precision(
      frame[[v]],
      v,
      call = call,
      loc = unique_key_loc(frame, v)
    )
  }

  if (!is_null(mos_var)) {
    mos_vals <- frame[[mos_var]]
    if (!is.numeric(mos_vals)) {
      abort_samplyr(
        "MOS variable {.var {mos_var}} must be numeric, not {.cls {class(mos_vals)[[1]]}}",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    if (anyNA(mos_vals)) {
      abort_samplyr(
        "MOS variable {.var {mos_var}} contains NA values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    if (any(mos_vals < 0)) {
      abort_samplyr(
        "MOS variable {.var {mos_var}} contains negative values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    if (any(is.infinite(mos_vals))) {
      abort_samplyr(
        "MOS variable {.var {mos_var}} contains infinite values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    # Leave all-zero MOS to the PPS selection error.
    if (any(mos_vals == 0) && sum(mos_vals) > 0) {
      n_zero <- sum(mos_vals == 0)
      cli_warn(
        c(
          "MOS variable {.var {mos_var}} contains {n_zero} zero value{?s}.",
          "i" = "Units with MOS = 0 have zero inclusion probability and will never be selected.",
          "i" = "Consider removing them from the frame or assigning a positive measure of size."
        ),
        class = "samplyr_warning_mos_zero"
      )
    }
  }

  if (!is_null(prn_var)) {
    prn_vals <- frame[[prn_var]]
    if (!is.numeric(prn_vals)) {
      abort_samplyr(
        "PRN variable {.var {prn_var}} must be numeric, not {.cls {class(prn_vals)[[1]]}}",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    if (anyNA(prn_vals)) {
      abort_samplyr(
        "PRN variable {.var {prn_var}} contains NA values",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
    if (any(prn_vals <= 0) || any(prn_vals >= 1)) {
      abort_samplyr(
        "PRN variable {.var {prn_var}} must have values in the open interval (0, 1)",
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
  }

  aux_vars <- stage_spec$draw_spec$aux
  if (!is_null(aux_vars)) {
    missing_aux <- setdiff(aux_vars, names(frame))
    if (length(missing_aux) > 0) {
      abort_samplyr(
        c(
          "Required {cli::qty(length(missing_aux))} auxiliary variable{?s} not found in frame:",
          "x" = "{.val {missing_aux}}"
        ),
        call = call,
        class = "samplyr_error_frame_missing_vars"
      )
    }
    for (av in aux_vars) {
      aux_vals <- frame[[av]]
      if (!is.numeric(aux_vals)) {
        abort_samplyr(
          "Auxiliary variable {.var {av}} must be numeric, not {.cls {class(aux_vals)[[1]]}}",
          call = call,
          class = "samplyr_error_frame_invalid"
        )
      }
      if (anyNA(aux_vals)) {
        abort_samplyr(
          "Auxiliary variable {.var {av}} contains NA values",
          call = call,
          class = "samplyr_error_frame_invalid"
        )
      }
      if (any(is.infinite(aux_vals))) {
        abort_samplyr(
          "Auxiliary variable {.var {av}} contains infinite values",
          call = call,
          class = "samplyr_error_frame_invalid"
        )
      }
    }
  }

  # Required-variable checks already established presence.
  bound_vars <- stage_spec$draw_spec$bounds
  if (!is_null(bound_vars)) {
    for (var in bound_vars) {
      if (anyNA(frame[[var]])) {
        abort_samplyr(
          "Count-bound variable {.var {var}} contains NA values",
          call = call,
          class = "samplyr_error_frame_invalid"
        )
      }
    }
  }

  # Required-variable checks already established presence.
  spread_vars <- stage_spec$draw_spec$spread
  if (!is_null(spread_vars)) {
    for (var in spread_vars) {
      values <- frame[[var]]
      if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
        abort_samplyr(
          "Spatial coordinate variable {.var {var}} must be finite numeric with no missing values",
          call = call,
          class = "samplyr_error_frame_invalid"
        )
      }
    }
  }

  invisible(TRUE)
}

#' @noRd
extract_control_vars <- function(control_quos) {
  if (is_null(control_quos) || length(control_quos) == 0) {
    return(character(0))
  }

  # all.vars() leaves out the functions called, such as desc() and serp(),
  # so a column named like one of them is still read.
  vars <- unique(unlist(lapply(control_quos, function(q) {
    all.vars(rlang::quo_get_expr(q))
  })))

  vars[vars != "."]
}

#' Refuse a weight that left the numeric range when its stages multiplied
#'
#' Each stage's weight is finite and positive, but their product across
#' stages or phases can overflow to infinity or underflow to zero.
#' @noRd
check_compound_weights <- function(weight, call = caller_env()) {
  bad <- !is.finite(weight) | weight <= 0
  if (!any(bad)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The weights of {sum(bad)} selected row{?s} cannot be stored as a
       number.",
      "x" = "The product of the row's stage and phase weights is outside
             the range of a double.",
      "i" = "Each stage's weight is valid on its own. Check the measures
             of size, rates and permanent random numbers that give a unit a
             chance this small."
    ),
    class = "samplyr_error_compound_weight",
    call = call
  )
}

#' Refuse a selected unit that had no positive chance
#'
#' A unit selected with chance zero gets an infinite weight, and no
#' estimator can read it. The built-in methods never select one, so it
#' comes from a registered method's `sample_fn` or from a defect. Every
#' route to a stage's selection passes here: execution, continuation and
#' replay.
#' @noRd
check_selected_chances <- function(weight, stage, method, call = caller_env()) {
  bad <- is.na(weight) | !is.finite(weight) | weight <= 0
  if (!any(bad)) {
    return(invisible(NULL))
  }
  n <- sum(bad)
  abort_samplyr(
    c(
      "Stage {stage} selected {n} unit{?s} with no positive chance of
       selection.",
      "x" = "A unit selected with chance zero would get an infinite weight.",
      "i" = if (startsWith(method, "pps_") || startsWith(method, "balanced_")) {
        "Method {.val {method}} returned {?it/them}. Check the sample
         function its registration gives."
      }
    ),
    class = "samplyr_error_zero_chance_selected",
    call = call
  )
}
