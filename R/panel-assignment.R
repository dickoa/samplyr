#' Panel assignment and rotation schedules
#'
#' How [execute()] divides a sample into panels with `panels`, the stage
#' at which `panel_stage` places the assignment, the content of a rotation
#' schedule, and the weights of an occasion returned by
#' `execute(master, period = p)`.
#'
#' # Subrounds and rotation groups
#'
#' `panels` accepts three forms.
#'
#' | `panels =`      | Declares        | Occasions        |
#' |-----------------|-----------------|------------------|
#' | `12`            | rotation groups | declared later   |
#' | a schedule      | rotation groups | as scheduled     |
#' | `subrounds(12)` | subrounds       | one per subround |
#'
#' Rotation groups are for a sample interviewed again, in which a unit
#' selected with certainty is in every occasion. [subrounds()] is for a
#' sample spread over the subrounds of one period and visited once, such
#' as the months of a yearly survey, in which a certainty unit belongs to
#' one subround like any other unit. With a count, [execute()] reports the
#' certainty units it keeps out of the rotation in a message.
#'
#' # How units are assigned
#'
#' The assignment is random, with fixed quotas. Within each stratum of the
#' assignment stage, the assignment units are taken in order and divided
#' into consecutive blocks. With a count, the base block size is
#' `2 * panels`, and the units left over are distributed over the blocks,
#' so a pool of 41 units with 4 panels has blocks of 9, 8, 8, 8 and 8
#' units. Each block has a fixed quota per panel, and its units are
#' permuted within the block. The panel sizes within a pool differ by at
#' most one. Blocks are consecutive in the `control` order of the
#' assignment stage, so every panel has the same spread over that order. A
#' pool smaller than the base block size is one block.
#'
#' With a count, or a schedule without reporting periods, the panel labels
#' are permuted, and each unit has panel `j` with probability
#' `1 / panels`. With reporting periods, the labels go to the rotation
#' groups first, so the probability of a panel can differ between panels
#' (see "Reporting periods").
#'
#' The assignment divides the selected sample and is not a further
#' sampling phase. It changes no inclusion probability and no `.weight`, so
#' the combined sample is analyzed with the recorded weights. A unit kept
#' by `on_empty` with no units below it is assigned too, and has no rows in
#' the sample. Panels are assigned once. A stage continuation keeps
#' `.panel`, and [execute()] stops with an error when `panels` is given
#' again for a sample that already has an assignment.
#'
#' # Assignment below the first stage
#'
#' By default panels are assigned at stage 1, and every unit below has the
#' panel of its stage-1 unit, so whole primary units rotate. `panel_stage`
#' places the assignment at a lower stage. The primary units are then kept
#' and the units within them rotate, as in an address panel. A pool is the
#' strata of the assignment stage within one selected parent, so pools are
#' smaller and `small_pool` applies more often. At a stage drawn with
#' replacement, each hit is assigned, so a unit selected twice can be in
#' two panels, and a household listed under two hits of its parent is
#' assigned under each.
#'
#' An assignment below the first stage is a design choice, not a default.
#' With the parent fixed while its units rotate, cross-sectional estimates
#' can be biased over time, and units that cannot move between parents give
#' balanced estimates of net change but not of gross change.
#'
#' # Certainty units
#'
#' With a count or a schedule, certainty units are assigned from separate
#' pools, use no rotating quota, and are in the sample at every occasion.
#' With [subrounds()], they are assigned with the other units of their
#' stratum, so each belongs to one subround and the units of a stratum are
#' spread over the subrounds as evenly as the stratum size allows. Certainty counts only at the assignment stage. A certainty
#' primary unit does not keep the units below it in every occasion when
#' `panel_stage` names a lower stage, and a unit selected with certainty
#' below the assignment stage is absent from the occasions at which its
#' parent is inactive.
#'
#' # Rotation schedules and occasions
#'
#' A schedule passed to `panels` states which panels are active at which
#' occasion, and `execute(master, period = p)` returns one occasion. A
#' schedule is a data frame with an integer `panel` column, an integer
#' `period` column, an optional integer `subround` column and an optional
#' logical `active` column. A combination that is absent is inactive. Each
#' (period, subround) pair is one occasion, `subround` is 1 when the column
#' is absent, and occasions follow the order of their pairs. The example
#' below declares four panels over two periods.
#'
#' Periods are numbered from 1 without gaps, and so are the subrounds of
#' each period, whose number can differ between periods. A panel appears
#' once per occasion. Other columns are ignored, so an svyplan schedule
#' table can be passed as it is. Its `wave` column, the place of an
#' interview in the rotation pattern, is not read as time, and a table with
#' `wave` and no `period` is rejected. The schedule is read when the master
#' is drawn, because the block size depends on it. With at least `r` of the
#' `k` panels active at each occasion, the base block size is
#' `k * ceiling(2 / r)`.
#'
#' An occasion is a probability subsample of the master. It is a two-phase
#' sample whose second phase is the activation of the panels, with the
#' blocks as second-phase strata. `.weight` is multiplied by the inverse of
#' the activation probability, which is the block's quota for the active
#' panels over the block size, and in general differs from `k / r`.
#' Certainty units are active at every occasion, with their weights
#' unchanged. [execute()] uses no random numbers to return an occasion, so
#' saving the master is enough to return it again.
#'
#' An occasion has its own integrity record, so [frame_summary()] and the weight
#' diagnostics accept it. By default, [as_svydesign()] exports it by ultimate
#' clusters, with the stage-1 units of the master as clusters, its stage-1
#' strata and no finite population correction, and without zones or variance
#' strata. An occasion of a one-stage master that selected every unit is
#' stratified by quota block instead, with the size of each block as finite
#' population correction. In the export by ultimate clusters,
#' [as_svydesign()] does not accept a `pps` specification, and an occasion
#' with a single primary unit cannot be exported. An occasion of a master
#' whose first stage is drawn by `bernoulli` or `pps_poisson` requires
#' `type = "gen_boot"` or `"fay_gen_rep"` in [as_svrepdesign()], and a window
#' of such occasions cannot be exported.
#'
#' With `method`, [as_svydesign()] exports the occasion through
#' [survey::twophase()], with the activation as the second phase. This export
#' requires every stage of the master to be drawn with equal probabilities
#' and a fixed sample size, because [survey::twophase()] reads the inclusion
#' probabilities of phase 1 from population counts. An occasion of
#' a master whose later stages are still drawn one period or cohort at a time
#' is exported from its own rows, and the two-phase export rejects it.
#'
#' An occasion that activates every unit is exported as the design of the
#' master. The receipt of an occasion records the execution of the master, so
#' [replay_design()] rebuilds the master and returns the occasion again, and
#' `saveRDS()` of an occasion also writes its master.
#'
#' The schedule does not renew the sample. Every panel comes from the frame
#' from which the master was drawn, and the panels of later periods are
#' drawn by a new [execute()] call on a later frame ([rotation_program()]).
#' For an `svyplan_schedule`, [execute()] reads the activity at startup and
#' checks the panel parameters before the assignment.
#'
#' # Windows of several occasions
#'
#' `execute(master, period = 1:4)`, and `execute(master, period = 1)` on a
#' schedule with subrounds, combine several occasions into one sample, such
#' as a year of quarters or a quarter of three monthly subrounds. Each row
#' has the occasion at which it was observed in `.period` and `.subround`,
#' and totals estimate the average over the window of the totals of the
#' occasions. The weight of a row is the weight of the unit at that
#' occasion divided by the number of occasions in the window, so each
#' occasion counts equally for any number of panels. A unit has a row
#' at each occasion of the window at which it is active.
#'
#' A small pool can have no active unit at an occasion of a period, because
#' the master guarantees a unit in each reporting period only. Its
#' occasions in that period are then combined into one weighting cell. This
#' requires a period whose occasions have the same number of panels, with no
#' panel active at two of them, and
#' rotation groups with the same number of panels at each subround of the
#' period. Otherwise [execute()] stops with an error.
#'
#' A window is exported by ultimate clusters, with the rows of a unit in one
#' cluster ([as_svydesign()]), and requires a master whose stages are all drawn.
#' The export crosses the strata with the blocks and the sets of occasions at
#' which units are active, collapses cells with one unit, and calibrates on the
#' activation multipliers. That variance overstates when strata have fewer units
#' than panels, and, as for every export by ultimate clusters, when the first
#' stage selects a large share of its units. A window has no separate receipt,
#' so [write_design()] rejects it and the receipt of the master gives it again.
#' [stack_periods()] accepts whole periods in which each unit has one row, and
#' single occasions.
#'
#' # Reporting periods
#'
#' A schedule whose fieldwork divides a reporting period, such as the
#' months of a quarter, gives the division in `subround`, with
#' `subround = 1:3` for the months of each quarter. An `svyplan_schedule`
#' built with `subrounds` contains it. A schedule in which every period has
#' one subround is assigned as one without subrounds.
#'
#' Panels with the same visits in every period form a rotation group, and
#' their subround distinguishes them. The pool check is then per period,
#' not per occasion: a pool must have more units than the groups inactive
#' in the period with fewest active groups. Labels go to the groups first
#' and to the subrounds second, so the first units of a pool are in
#' different groups and spread over the months.
#'
#' `execute(master, period = p)` returns a whole period as a window of its
#' occasions, under the conditions given in "Windows of several occasions". A single occasion, `execute(master, period = p, subround = s)`,
#' can have no unit of a small pool, and [execute()] then stops with an
#' error. A window of whole periods requires a unit of each pool in each
#' period, and the conditions on the occasions of each period given above. A window that starts or ends within a period requires one
#' in the occasions it covers in each period, so a small stratum can make
#' such a window fail while every period can be returned.
#'
#' # Cohorts in retained primary units
#'
#' In most rotating household surveys a rotation group is a set of primary
#' units. The households of a unit are drawn when its group enters, from a
#' listing updated then, and kept for a run of visits. These households are
#' a cohort. When its visits end, the primary unit leaves the sample or
#' receives a new cohort from a new listing. A schedule states this with an
#' optional `visit` column, the interview number of the cohort of the row,
#' `NA` where a panel is inactive. A new cohort opens where `visit` is 1.
#' Without the column, each panel has one cohort, from its first active
#' occasion. An optional `cohort` column, as in an svyplan schedule, must
#' change within a panel exactly where `visit` is 1. An occasion has
#' `.visit`, the interview number within the cohort of the unit.
#'
#' The stages below the panels are then drawn where cohorts open, with
#' `execute(master, listing, period = p, subround = s)` ([execute()]), from
#' the full current listing of the primary units. [execute()] reads the
#' full listing, excludes the units drawn by earlier cohorts of the same
#' primary unit, and draws the new cohort from the others. Its weights, `frac` and allocation are computed on
#' the whole listing, so every cohort estimates the whole population. For a
#' draw of fixed size within one pool from a stable listing, in which no
#' unit is added or removed between cohorts, this is exact for simple random
#' sampling, and for the first-order inclusion probabilities of systematic
#' sampling. Units added to
#' the listing since the earlier cohorts receive the same weight, although
#' their inclusion probability is larger. The approximation depends on the
#' number of units added and on the share of the listing already drawn.
#' A sample size larger than the units left selects all of them,
#' with a warning.
#'
#' A schedule with several cohorts per panel requires the stage below the
#' panels to declare its units with [cluster_by()] and to use `"srswor"` or
#' `"systematic"`. That stage cannot be drawn with the master, because every
#' cohort would then have the same units. [execute()] stops with an error
#' on a listing from which the units drawn before were removed, and on a
#' pool in which earlier cohorts drew every unit. It warns at the first
#' cohort when a pool has fewer undrawn units than the cohorts still to
#' open require. A listing that lacks only some of the units drawn before
#' is used, the missing units are treated as gone from the population, and
#' [execute()] warns for the units of the latest cohort of each primary
#' unit. To stop on that warning, convert it to an error with a calling
#' handler:
#'
#' ```r
#' withCallingHandlers(
#'   execute(master, listing, period = 5, seed = 5),
#'   samplyr_warning_cohort_listing = function(w) {
#'     rlang::abort(conditionMessage(w), parent = w)
#'   }
#' )
#' ```
#'
#' An occasion contains the current cohort of each active panel and is exported
#' by ultimate clusters from its own rows as soon as those cohorts are drawn.
#' Its periods are stacked with [stack_periods()] for change. A master whose
#' panels have several cohorts is never complete, as a rotating survey never is,
#' and it still enters a [rotation_program()] as the startup selection. Units
#' active at every occasion are outside the rotation, keep the units drawn under
#' them at the first occasion drawn, and have no visit. The frame digest records
#' each cohort by the occasion at which it opened. In a later cohort, `N` counts
#' the units left after the exclusion, and `n_excluded` the units excluded, so
#' the weights count `N + n_excluded` units. [summary()][summary.tbl_sample]
#' shows both, as in "N_h 8 of 10 listed".
#'
#' # Drawing the later stages occasion by occasion
#'
#' The later stages of a master divided into [subrounds()] at stage 1 can
#' be drawn subround by subround, as listing proceeds in the field.
#' `execute(master, listing, period = 1, subround = s)` draws every
#' remaining stage under the units of subround `s` and returns the master,
#' so the calls are chained:
#'
#' ```r
#' master <- execute(master, listing_3, period = 1, subround = 3,
#'                   seed = 103)
#' ```
#'
#' - The listing requires rows for every unit of subround `s`, keyed by
#'   the cluster ids of the master, unless the stage is drawn with
#'   `on_empty = "warn"` or `"silent"`, which keeps a unit without rows with
#'   no units below it. Rows under other subrounds are ignored, so one growing listing file can be passed each time. Strata
#'   and weights come from the master.
#' - Each subround is drawn once, in any order, with its own `seed`.
#'   `stages`, when given, must name every remaining stage.
#' - Until every subround is drawn, the master has its first-stage rows,
#'   and other functions treat it as the first-stage sample. `print()` and
#'   [summary()][summary.tbl_sample] show the subrounds drawn, and an ordinary continuation
#'   stops with an error. `execute(master, period = 1, subround = s)`
#'   returns a drawn subround with exact weights. That sample is
#'   provisional: [as_svydesign()] and [as_svrepdesign()] export it by
#'   ultimate clusters and [stack_periods()] stacks it, but the two-phase
#'   export and [write_design()] reject it.
#' - The call that draws the last subround returns the completed sample,
#'   with every stage executed, as in `execute(master, listing)` with other
#'   random numbers. Its frame digest contains the pools and selections of
#'   every subround.
#' - [write_design()] records the call of the master and of each subround
#'   in order, and [replay_design()] replays them with one frame per call.
#'
#' A master with a rotation schedule is drawn the same way, cohort by
#' cohort. The call at an occasion draws the units of the panels whose
#' cohort opens there, and the first call also draws the units active at
#' every occasion. `execute(master, listing, period = p)` stops with an error
#' at an occasion that opens no cohort, and `execute(master, period = p)`
#' returns that occasion from the cohorts drawn before.
#'
#' # Pools too small for a schedule
#'
#' A pool of `m` units leaves `panels - m` panels empty, so an occasion
#' that activates `r` panels selects no unit of the pool when
#' `m <= panels - r`. Those units would have an inclusion probability of
#' zero at that occasion, which biases its estimator. With
#' `small_pool = "error"`, the default, [execute()] stops with an error
#' before any panel is assigned and names the pools. With `"permanent"`,
#' the units of those pools are active at every occasion with probability
#' 1, with a warning. The weights are exact, but occasion sizes, overlap and
#' repeated interviews increase. With reporting periods the rule counts
#' groups per period, as described above. The rule applies only with a
#' schedule, because a count declares no occasion. A pool with a single
#' active unit is still assigned, and is marked as having no within-block
#' variance estimate.
#'
#' With [subrounds()], a stratum must have at least as many units as
#' subrounds, and `small_pool = "permanent"` is not available, because a
#' unit active in every subround is not visited once. An `svyplan_schedule`
#' does not accept `"permanent"` or certainty units, because its overlap
#' assumes that every unit rotates. Under `horizon_policy = "continuing"`,
#' its schedule includes the interviews owed after the horizon, and the
#' check covers those occasions too. `"truncate_lives"` ends the lives at
#' the horizon and removes those occasions from the check.
#'
#' # Weights of a subset of panels
#'
#' Weights are not adjusted for panel membership, and are valid for the
#' combined sample. A subset of the panels is a simple random subsample
#' without replacement within each block, with the block's realized quota
#' over the block size as conditional probability, not `1 / panels`. So
#' multiplying the weights of one panel by `panels` is not valid in
#' general. [write_design()] records the block sizes and the realized
#' quotas, and [joint_expectation()] with `period` measures the overlap of
#' two occasions from the same record.
#'
#' @seealso [execute()], [rotation_program()] for programs of several
#'   selections, [stack_periods()] for stacking occasions or reporting
#'   periods.
#'
#' For the variance of an occasion and of a window, the collapsed cells and
#' the calibration on the activation multipliers, and the weighting of new
#' cohorts in retained primary units, see
#' [Rotating panels and master samples](https://www.ahmadoudicko.com/sampling-design-r-book/chapters/20-panels-master-samples.html)
#' in the book *Survey Sampling Design with R*.
#'
#' @examples
#' frame <- data.frame(id = 1:16, y = 1:16)
#' schedule <- data.frame(
#'   panel = rep(1:4, times = 2),
#'   period = rep(1:2, each = 4),
#'   active = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
#' )
#' master <- sampling_design() |>
#'   draw(n = 12) |>
#'   execute(frame, seed = 1, panels = schedule)
#' table(master$.panel)
#'
#' ## The occasion of period 1 estimates the frame total
#' first <- execute(master, period = 1)
#' sum(first$.weight)
#'
#' @family panels and rotation
#' @name panel_assignment
NULL
