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
#' Warnings and messages likewise inherit `samplyr_warning` and
#' `samplyr_message`.
#' The function pages describe each refusal in words. The tables below give
#' the classes a script is most likely to catch, with the functions that
#' raise each and the condition. For a refusal that is not listed, `class()`
#' of the caught condition gives its class.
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
#' | `samplyr_error_stage_seed_reused` | [execute()] | A continuation or new phase run with the seed of an earlier call of its sample |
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
#' | `samplyr_error_survey_empty_sample` | [as_svydesign()], [as_svrepdesign()], [design_effect()], [effective_n()], [varcomp()] | A sample with no rows |
#' | `samplyr_error_export_one_unit` | [as_svydesign()] | A first stage holding a single unit not taken with certainty, outside any stratum, or a random-size first stage that selected one unit |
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
#' | `samplyr_error_sample_incomplete` | [design_effect()], [effective_n()] | A sample with stages still to draw |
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
#' | `samplyr_error_disposition_stage` | [execute()] | `response_status` on a stage it cannot record: the last stage, a stage already recorded, a second phase or a sample drawn in panels |
#' | `samplyr_error_disposition_codes` | [execute()] | Codes or sizes a record cannot use |
#' | `samplyr_error_disposition_export` | [as_svydesign()], [as_svrepdesign()], [share_weights()], [stack_frames()], [varcomp()] | A route that would build the stages of units recorded as not fielded |
#' | `samplyr_error_program_cohort_schedule` | [rotation_program()] | A master whose panels open several cohorts, entering after period 1 or scheduled otherwise than by its own schedule |
#' | `samplyr_error_serialize_unsupported` | [write_design()], [design_json()], [read_design()] | A value a design file cannot hold exactly: identifiers beyond the exact integer range, a control expression other than bare columns with `desc()` or `serp()`, a value of another class, overlaps from [exante_overlaps()], or a weight-share record of another version |
#' | `samplyr_error_receipt_chained` | [replay_design()] | A chained receipt that does not record its earlier calls |
#' | `samplyr_error_receipt_no_seed` | [replay_design()] | A call run without a seed that read the random stream |
#' | `samplyr_error_replay_frame_count` | [replay_design()] | A wrong number of frames |
#' | `samplyr_error_replay_occasion` | [replay_design()] | A record whose panels and pools contradict each other |
#' | `samplyr_error_replay_phase_frame` | [replay_design()], [design_json()], [write_design()] | A first recorded call given the wrong input: a frame for a phase drawn from a modified sample, or a sample for a call that drew from a frame |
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
#'   sample, or draws a new phase from one, with the seed of an earlier call
#'   of that sample restarts its stream, so the two selections are not
#'   independent, so it is refused with `samplyr_error_stage_seed_reused`
#'   when both calls draw at random, that is outside permanent random numbers
#'   and stages that take every unit, and both are replicated or neither is.
#'   Panel assignment does not count as a draw, and the seeds of occasion
#'   draws are not compared.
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
#'   On a stage above the last that draws no reserve, it records instead
#'   which units the field could not reach, with `unit_size`, and leaves
#'   the weights unchanged ([units_not_fielded]).
#' @param unit_size A column of the sample that counts the final units of
#'   each unit of the stage recorded by `response_status`, such as the
#'   households of an EA. It weights the units not fielded in the export,
#'   and is required when a stage without a reserve is recorded.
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
#' | `execute(partial, response_status = col, unit_size = size)` | Record the units not fielded | No |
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
#' keeps what every stage's inclusion probabilities were computed from.
#' Every other column with one value per unit of its register, such as a
#' coordinate or an area name, is carried as well, so the sample holds what
#' one merged frame would give. The whole register is read, so the columns
#' carried do not depend on the units drawn. A column that varies within a
#' unit is not carried. A column added to a sample between two calls exists
#' on its rows alone, and is carried when it holds one value per unit there.
#' A register holding a column of the same name keeps its own, and a stage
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
#' # Recording the units not fielded
#'
#' `execute(partial, response_status = col, unit_size = size)` on a stage
#' without a reserve, above the last, records the units the field could not
#' reach, such as an EA closed by insecurity. It keeps the fielded units
#' with their weights, and the export adds a row for each of the others so
#' the analysis can adjust for them. [units_not_fielded] gives the workflow
#' and the export.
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
        "{.arg unit_size} goes with {.arg response_status}.",
        "i" = "It names the size of the units a stage could not field, when
               their codes are recorded."
      ),
      class = "samplyr_error_execute_argument"
    )
  }
  # Settling or recording reads the codes of units already drawn.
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
        warn_samplyr(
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
  if (is_null(reps)) {
    abort_reused_stage_seed(
      result,
      seed,
      linked = c(list(.data), frames),
      stages = schedule$stages,
      call = user_call
    )
  }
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
  reserved <- execute_argument_names()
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
