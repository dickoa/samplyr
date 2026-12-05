#' Variance estimation by selection method
#'
#' Which variance estimator each selection method reaches at export, and how
#' exact it is. Selection support and variance support are separate
#' contracts. Every method in [selection_methods] draws a sample, but not
#' every one has an exact variance estimator in the survey framework.
#'
#' A sample reaches `survey` in three ways. [as_svydesign()] linearizes,
#' with Brewer's approximation for PPS stages unless `pps` is given. For a
#' single-stage sample, a joint-probability matrix from [joint_expectation()]
#' passed as `pps = survey::ppsmat()` replaces that approximation.
#' [as_svrepdesign()] builds replicate weights through `survey`'s generic
#' types, svrep's Rao-Wu-Yue-Beaumont (RWYB) bootstrap, or samplyr's
#' generalized replicates of the sample's own variance estimator.
#' [variance_estimators()] reports, before anything is drawn, which
#' estimators a design supports, which only approximately, and which the
#' export would refuse.
#'
#' # Method families and their variance estimators
#'
#' Each entry gives the first-order chances of a method or family, what
#' [joint_expectation()] gives for pairs of units, and how the export
#' estimates the variance.
#'
#' \describe{
#'   \item{`srswor`}{Exact inclusion probabilities. Pair probabilities follow
#'     from SRS formulas, which [joint_expectation()] does not expose. The
#'     variance uses SRS with an FPC, standard replicates or RWYB.}
#'   \item{`srswr`, `pps_multinomial`}{Exact expected hit counts, and exact
#'     joint hits for PPS. The variance treats each draw as an occurrence with
#'     replacement, with standard replicates or RWYB.}
#'   \item{`systematic`}{Exact inclusion probabilities. Pair probabilities are
#'     not exposed. The variance uses the SRS approximation under
#'     `systematic_variance`, or generic replicates.}
#'   \item{`pps_systematic`}{Exact inclusion probabilities, and an exact
#'     order-specific joint matrix, in which zero pairs may occur. The
#'     variance uses Brewer's approximation under `systematic_variance`, a
#'     joint matrix, or generic replicates.}
#'   \item{`bernoulli`, `pps_poisson`}{Exact independent probabilities, and an
#'     exact Poisson joint matrix for PPS. The variance is the analytic
#'     Poisson variance of a single stage, or RWYB for the supported clustered
#'     and multi-stage designs.}
#'   \item{`pps_brewer`, `pps_cps`, `pps_sampford`}{Exact inclusion
#'     probabilities. Pair probabilities are exact for CPS and Sampford,
#'     and for Brewer with two draws per selection pool or in a pool small
#'     enough to enumerate, and approximate for Brewer otherwise. The variance uses Brewer's approximation by
#'     default, an explicit joint matrix, or PPS-compatible replicates,
#'     including an approximate RWYB.}
#'   \item{`pps_sps`, `pps_pareto`}{Approximate targets, and pair
#'     probabilities from the high-entropy approximation using those targets.
#'     The variance uses Brewer's approximation or generic PPS-compatible
#'     replicates, with no built-in RWYB mapping.}
#'   \item{`pps_chromy`}{Exact expected hit counts and exact joint hits.
#'     The variance uses a with-replacement or generic replicate
#'     approximation to minimum replacement, or Sen-Yates-Grundy on the
#'     extra hits in the generalized types, with no built-in RWYB mapping.}
#'   \item{`pps_systematic_mr`}{Exact expected hit counts, and exact joint
#'     hits, in which zero pairs may occur. The variance uses a
#'     with-replacement approximation under `systematic_variance`, or generic
#'     replicates, with no built-in RWYB mapping.}
#'   \item{Unconstrained `cube`}{Exact inclusion probabilities under the
#'     method contract, and pair probabilities from the high-entropy
#'     approximation. The variance uses approximate linearization or generic
#'     replicates, with no built-in RWYB mapping.}
#'   \item{`cube_wr`}{Exact expected hit counts under the method contract,
#'     and no joint expected hits. Linearization and the generic replicates
#'     treat every hit as drawn with replacement. The generalized types
#'     treat as random only the hits beyond the whole part of each unit's
#'     expected hits, with no built-in RWYB mapping.}
#'   \item{Bounded `cube`, `lpm2`, `scps`}{Exact inclusion probabilities under
#'     the method contract. Pair probabilities are refused, and so is
#'     linearization. The variance uses the generalized replicates, the
#'     generic `subbootstrap`, or `mrbbootstrap` when no size is given.}
#'   \item{Custom methods}{First-order quality as declared, exact or
#'     approximate, and joint support as registered. The variance depends on
#'     the variance-family declaration and the adapter checks.}
#' }
#'
#' Joint information means [joint_expectation()], which exposes PPS and
#' balanced-family quantities. A stage's joint matrix does not cover the
#' final units of a multi-stage design. Exact first-order probabilities do not
#' imply exact variance or confidence-interval coverage, since finite-sample
#' PPS total estimators can be skewed. `vignette("survey-analysis")` shows a
#' log-scale interval for strictly positive domain totals.
#'
#' # Linearization with Brewer's approximation
#'
#' Fixed-size PPS stages without replacement (`pps_brewer`, `pps_systematic`,
#' `pps_cps`, `pps_sampford`, `pps_sps`, `pps_pareto`) are linearized by
#' default with Brewer's approximation (`pps = "brewer"` in `survey`), which
#' derives joint inclusion probabilities from the marginal ones (Berger
#' 2004). Brewer names the variance estimator here, not the selection
#' algorithm, so a Sampford sample gets the same default. It is not an exact
#' substitute for the joint probabilities, and its accuracy depends on the
#' design and population. [as_svydesign()] documents each value of `pps`.
#'
#' # Linearization with joint probabilities
#'
#' A matrix from [joint_expectation()] is exact for CPS, Sampford, systematic
#' PPS and Poisson selection, and for Brewer's method with two draws per
#' selection pool or in a pool small enough to enumerate
#' ([joint_expectation()] gives the sizes). The exact joint probabilities
#' of Brewer's method have a cost that grows combinatorially with the
#' sample size (Brewer 1975, sec. 3), so Brewer in a larger pool, SPS,
#' Pareto and unconstrained cube use the high-entropy approximation (Hajek
#' 1964; Brewer and Donadio 2003).
#'
#' `survey` applies a matrix to one stage and matches it by row, so the sample
#' needs one row per stage-1 unit. On a fixed-size stage drawn with unequal
#' probabilities without replacement, [as_svydesign()] defaults to
#' `variance = "YG"` unless `variance` is supplied, because the
#' Horvitz-Thompson quadratic form can be negative even with an exact
#' matrix. A multi-stage sample is exported at stage 1 with a warning, and one
#' with several rows per stage-1 unit is refused
#' (`samplyr_error_pps_rows_per_psu`). Systematic PPS matrices often hold
#' zero pair probabilities, which rule out a design-unbiased variance
#' estimator. A sampled matrix cannot show that every population pair is
#' positive, so supplying one for systematic PPS warns.
#'
#' # Replicate weights
#'
#' The generic types resample first-stage units within first-stage strata
#' and reach the later stages only through them. `"mrbbootstrap"` uses the
#' sampling fraction of every stage drawn with equal probabilities, and
#' refuses a stage drawn with unequal probabilities without replacement.
#' RWYB uses the probabilities of every
#' stage for SRS, draws with replacement, Poisson selection and PPS without
#' replacement, the last with approximate joint probabilities.
#' [as_svrepdesign()] documents each type, the designs it suits, and the
#' first-stage treatments that make it approximate. Replicates do not recreate
#' ordering, balancing, spatial spreading or hard constraints.
#'
#' `"gen_boot"` and `"fay_gen_rep"` build their replicates from the sample's
#' own variance estimator, one term per stage: Sen-Yates-Grundy with exact
#' joint probabilities for CPS and Sampford and for Brewer in a stratum
#' small enough to enumerate, Brewer's approximation for the other
#' fixed-size PPS methods, and the SRS, with-replacement and Poisson
#' estimators for the rest. A multi-stage CPS or Sampford sample keeps its
#' exact first-stage term this way, which the joint-probability route,
#' using stage 1 only, cannot. The section "Generalized replicates" below gives the
#' estimator, and [as_svrepdesign()] the methods these types refuse.
#'
#' `"random_groups"` is the exception. Its replicates are independent samples
#' of the whole design from `execute(reps = R)`, so their spread is a
#' variance for any selection method, ordering, balancing and systematic
#' starts included, at a cost of R samples and R - 1 degrees of freedom
#' (Wolter 2007, ch. 2).
#'
#' # Systematic stages
#'
#' `systematic` stages are linearized with the SRSWOR estimator and
#' `pps_systematic` stages with Brewer's approximation. A systematic design
#' with interval \eqn{k}{k} has only \eqn{k}{k} distinct samples per stratum,
#' and one sample cannot estimate its variance without assumptions about
#' the frame order (Wolter 2007, ch. 8). The approximations are close when
#' the order is unrelated to the outcome. They overstate the variance when
#' the order follows a trend in the outcome, which acts as implicit
#' stratification, and they can understate it severely when the frame has
#' a periodicity that matches the interval. Resampling replicate types do
#' not recreate the ordered systematic draw, so they share these errors.
#' `type = "random_groups"` is the exception, because it repeats the whole
#' design with a new random start.
#' Both export functions warn once about these stages, and
#' `systematic_variance = "approximate"` records that the approximation was
#' accepted. Census stages are exempt, and so are stages that drew one unit
#' in each pool, such as one unit per stratum. One random start then takes
#' each unit with its chance, whatever the order. A `pps_systematic` first
#' stage exported by [as_svydesign()] with a `pps` object the caller
#' supplies is exempt as well.
#'
#' The generalized replicate types of [as_svrepdesign()] can use successive
#' differences in the sampler's order instead (`variance_options =
#' list(systematic = "sd1")` or `"sd2"`), which follow a smooth order more
#' closely than the SRS approximation but can understate the variance of a
#' frame ordered along a trend. For an outcome linear in the position, the
#' expectation of SD1 is
#' \eqn{6 (1 - f) k^2 / ((k^2 - 1) n)}{6 (1 - f) k^2 / ((k^2 - 1) n)}
#' of the true variance for an interval \eqn{k}{k}, so it underestimates
#' once \eqn{n}{n} exceeds about six. Periodicity stays undetectable, and
#' the warning stays.
#'
#' `pps_systematic_mr` stages are exported with replacement, with no FPC,
#' and warn the same way. The direction of the error again depends on the
#' frame order. Take four units of equal size in the order 1, 2, 3, 4 with
#' \eqn{y = (0, 1, 0, 1)}{y = (0, 1, 0, 1)} and a take of 2. The draw selects
#' units 1 and 3 or units 2 and 4, so the estimated total is 0 or 4 and the
#' true variance is 4. The exported variance is 0 for both samples, since
#' the two hits of a sample carry the same value. The error can also go
#' the other way. Units of sizes 2, 1 and 1 with a take of 4 always get 2, 1
#' and 1 hits, so the estimated total has no variance, yet for
#' \eqn{y = (1, 3, 7)}{y = (1, 3, 7)} the exported variance is 37.7. A frame
#' sorted by a variable related to the outcome also pushes the variance up.
#' A take of \eqn{N}{N} or more, or expected hits of one or more, count
#' draws, not units taken with certainty, so they do not make a
#' `pps_systematic_mr` stage a census. A stage whose every unit was taken with
#' certainty, by a certainty rule, is one: the export gives it no variance and
#' raises no warning.
#'
#' # Certainty units
#'
#' Under linearization, units with inclusion probability one at a stage
#' exported with Brewer's treatment form a take-all stratum within the
#' stage's own strata and parents, however they reached probability one,
#' balanced designs included. As a census, the stratum contributes no
#' variance and no degrees of freedom (Cochran 1977, sec. 5.8; Sarndal
#' et al. 1992, sec. 3.7). Random-size designs keep the Poisson treatment.
#' RWYB gives a certainty unit the factor one.
#'
#' The generic replicate types make a certainty PSU its own stratum and
#' resample the stage-2 units of each of its strata \eqn{h}{h} as drawn
#' with replacement, which leaves out stage 2's correction
#' \eqn{1 - f_h}{1 - f_h}. When stage 2 drew the stratum with equal
#' probabilities without replacement and no later stage samples inside its
#' units, [as_svrepdesign()] replaces each replicate weight of the
#' stratum's rows by
#' \deqn{w_k^{(r)*} = w_k + \sqrt{1 - f_h}\,\left(w_k^{(r)} - w_k\right),}{w*_k(r) = w_k + sqrt(1 - f_h) (w_k(r) - w_k),}
#' where \eqn{w_k}{w_k} is the full-sample weight and \eqn{w_k^{(r)}}{w_k(r)}
#' the weight in replicate \eqn{r}{r}. This multiplies the stratum's
#' contribution to the variance of a linear estimator by
#' \eqn{1 - f_h}{1 - f_h}. For a total, the jackknife and balanced types
#' then give the without-replacement variance of the stratum exactly, and
#' the bootstrap types in expectation. One factor serves every unit of the
#' stratum, since the replicates contrast those units with each other. A
#' stratum with a unit sampled below it, or a PPS stage 2, keeps the
#' with-replacement treatment, which tends to overstate its contribution
#' (`samplyr_warning_replicate_certainty_stage_wr`).
#'
#' Splitting certainty units out can leave a stratum with one probability
#' unit, whose variance is not estimable. [as_svydesign()] then warns
#' (`samplyr_warning_lonely_psu`), and `options(survey.lonely.psu = "adjust")`
#' or variance strata declared on [stratify_by()] resolve it. RWYB refuses such a
#' stratum (`samplyr_error_rwyb_singleton`) unless the stage is Poisson or
#' `lonely.psu = "certainty"` is given at the final stage. `"bootstrap"`
#' refuses a first-stage stratum of one sampled unit, and `"mrbbootstrap"`
#' one at any stage (`samplyr_error_svrep_conversion_failed`), whatever
#' `survey.lonely.psu` says, since survey's resampling keeps such a unit in
#' every replicate and gives it no variance.
#'
#' A certainty PSU that keeps one unit at stage 2 is such a stratum.
#' `"JKn"`, `"BRR"`, `"Fay"`, `"bootstrap"`, `"subbootstrap"` and
#' `"mrbbootstrap"` then refuse the sample
#' (`samplyr_error_svrep_conversion_failed`), and so does RWYB.
#' `options(survey.lonely.psu = "adjust")` lets `"JKn"` through. Drawing at
#' least two stage-2 units in every PSU that can be taken with certainty
#' avoids the refusal under every type. `frame_summary(design, frame,
#' stages = 1)` shows those PSUs before selection, in `n_certainty`, and
#' [variance_estimators()] reports the refusal when its frame reaches
#' stage 2.
#'
#' The ultimate-cluster export of [as_svydesign()] with `stages = 1` keeps
#' the first stage's strata and units. A primary unit taken with probability
#' 1, by a certainty rule or because its stratum was taken whole, is no draw
#' there. When the next stage drew two units or more inside it, it is a
#' stratum of its own whose next-stage units are the clusters. When nothing
#' below it is random, with no stage below or every unit below taken, it is
#' a census stratum of its own and adds no variance. When the next stage
#' drew a single unit inside it, as one household in a certainty EA, a
#' stratum of its own could not estimate the variance below. It then stays a
#' draw of its stratum, and the spread between that stratum's units stands
#' in for the variance below it (`samplyr_message_stage_certainty_drawn`). A
#' stage drawn with replacement has no such units, even where a unit expects
#' one hit or more.
#'
#' # Variance strata
#'
#' Variance strata group design strata for the variance only, when a stage
#' draws too few units per stratum to give a variance of its own. They come
#' from `stratify_by(variance_strata = )`, or from a certainty plan solved
#' with `svyplan::n_alloc_joint(n_psu_per_zone = 1)`, which draws one PSU
#' per zone and fixes the groups of zones before selection, recorded in
#' `.variance_group_1` and possibly crossing strata (Valliant, Dever and
#' Kreuter 2018, sec. 15.5.3). [stratify_by()] gives the collapsed strata
#' estimator and its expectation (Wolter 2007, sec. 2.5).
#'
#' Every export treats the groups by the same rule. A unit taken with
#' certainty, a stratum taken whole included, stays a stratum of its own
#' and keeps the variance of its later stages. The other units of a group
#' that pools several strata or zones are treated as drawn with replacement,
#' so they carry no finite population correction and pass nothing to the
#' stages below them, whose variance is inside the unit totals. A group
#' equal to one design stratum keeps the design's form and correction.
#' [variance_estimators()] reports a stage with pooled groups as
#' approximate under every type.
#'
#' Linearization and the generalized replicates accept pooled groups beside
#' groups of one stratum. `"BRR"` and `"Fay"` need an even number of drawn units
#' in every group. `"JKn"`, `"auto"` and `"bootstrap"` take one form of
#' correction per stage. They accept a stage pooled throughout, and refuse one
#' that pools some strata and leaves others with their correction, a
#' stratum taken whole included (`samplyr_error_variance_strata_unsupported`).
#' RWYB treats the pooled units as drawn with replacement when every unit of
#' the stage outside certainty is pooled, and refuses the mix with the same
#' class. A joint-probability matrix does not describe units treated as
#' drawn with replacement, so the `pps` argument is refused for a stage with
#' pooled groups.
#' `"random_groups"` repeats the whole design and needs no grouping.
#' [variance_estimators()] says which of these a design reaches.
#'
#' Declared variance strata are used at any stage of a single-phase sample.
#' At a later stage they group the strata of each parent unit, and the
#' stage's variance enters with its parents' inclusion probabilities, as
#' without them. The generic types resample stage 1 and the next-stage units
#' of a PSU taken with certainty, so they use a later stage's groups under
#' such a PSU only. A second phase, an occasion or window, a frame stack,
#' shared weights and a settled reserve refuse declared variance strata
#' (`samplyr_error_variance_strata_unsupported`).
#'
#' # Selected units with nothing below them
#'
#' A unit accepted by `on_empty` with nothing selected under it keeps its
#' zero in every total, but it has no row, and survey learns its units from
#' rows. A primary unit left with no row at all would take its zero total
#' out of the variance between primary units, which then understates it. The export adds zero rows for it instead, one per
#' empty unit it holds and per draw. A zero row carries its unit's values
#' for the stages above, its frame variables included, and below it a
#' single unit taken whole, so it adds no variance of its own. Its weight is
#' 0, so totals and counts are unchanged, its `.sample_id` is `NA`, and its
#' analysis variables are `NA`, so estimates need `na.rm = TRUE`, which
#' keeps the row in the variance:
#'
#' ```r
#' svy <- as_svydesign(sample)
#' survey::svymean(~income, svy, na.rm = TRUE)
#' ```
#'
#' Every route of [as_svydesign()] and [as_svrepdesign()] carries the zero
#' rows, RWYB, shared weights, two phases and occasions included. A two-phase
#' export holds a phase-1 zero row as a unit phase 2 did not reach, and an
#' occasion holds the zero rows of the panels it activates. Brewer's
#' approximation still errs when units with a measure of size have a total
#' of zero, as it does for any such unit. Under `on_empty = "warn"` the
#' export warns (`samplyr_warning_export_empty_parent`) and counts the rows
#' it added.
#'
#' A design that holds zero rows has three limits from survey.
#' `survey::degf()` leaves out rows of weight 0, so it counts one primary
#' unit fewer per empty one, which widens a confidence interval. And
#' `survey::calibrate()` cannot take a row of weight 0 in a linearized
#' design, and the estimates after it fail. `survey::postStratify()` and
#' `survey::rake()` on either design, and `survey::calibrate()` on a
#' replicate design from [as_svrepdesign()], work once the calibration
#' variables have a value on the zero rows. Any value serves, since the
#' weight is 0.
#'
#' The third limit is in `survey::twophase()`, which treats every phase-1
#' row as a unit phase 2 might have drawn, though phase 2 could never draw
#' a zero row. A two-phase export is refused where that stops survey
#' (`samplyr_error_twophase_empty_unit`). That happens when phase 2 lies in
#' one primary unit and every other one is empty, when phase 2 takes every
#' unit it can draw beside joint probabilities, and when the zero row has a
#' phase-2 stratum value that no phase-2 row shares. The sample is valid in
#' each case. Totals and means from `.weight` are right.
#'
#' An empty unit below the first stage, inside a primary unit that still
#' has rows, keeps no row, since a household with no eligible member is the
#' common case and its sample has to calibrate. The total of its primary
#' unit is right, and the variance within that primary unit leaves the
#' empty unit out, which matters only at large first-stage sampling
#' fractions. Under
#' `on_empty = "warn"`, [as_svydesign()] says so
#' (`samplyr_warning_export_empty_parent`). RWYB resamples every stage, so
#' it gives such a unit a zero row too, and also a unit in which a later
#' Poisson stage selected nothing, which execution records. Its estimated
#' total is zero, and so is the usual estimate of the variance within it,
#' which sums over the units drawn. A sample that lacks the record, such as
#' one rebuilt from another, is refused
#' (`samplyr_error_rwyb_missing_parents`).
#'
#' # Random-size Poisson methods
#'
#' `bernoulli` and `pps_poisson` select units independently, so the sample
#' size is random and Brewer's approximation would understate the variance. A
#' single-stage design, or one with one row per sampled cluster, is exported
#' with `survey::poisson_sampling()`, the Horvitz-Thompson Poisson variance
#' (Sarndal et al. 1992, sec. 2.8). A multi-stage design with a Poisson stage,
#' or a clustered one with several rows per cluster, needs `type = "rwyb"`.
#' Linearization and the generic replicate types refuse it, since they can
#' lose the variance of the random size.
#'
#' # Minimum replacement
#'
#' `pps_chromy` and `pps_systematic_mr` give each unit
#' \eqn{\lfloor E(n_i) \rfloor}{floor(E(n_i))} or
#' \eqn{\lceil E(n_i) \rceil}{ceiling(E(n_i))} hits, which is neither
#' with nor without replacement. Following Chromy (2009), both are exported
#' like a with-replacement stage, with no FPC and no `pps` argument, and
#' the generic replicate types treat them that way. RWYB refuses them. For
#' `pps_chromy`, that Hansen-Hurwitz treatment (Hansen and Hurwitz 1943) can
#' be strongly conservative when the frame order acts as implicit
#' stratification. In a simulated population, Chromy (2010) found it
#' consistently above the true variance, and with-replacement forms with an
#' approximate finite population correction moderately below it. The
#' generalized types (`"gen_boot"`, `"fay_gen_rep"`) narrow that treatment to
#' the hits beyond the whole part of each unit's expected hits, the only
#' random ones, so a stratum whose expected hits are all whole adds no
#' variance at its stage. `minimum_replacement = "brewer"` adds a finite
#' population correction to those hits, for a frame order unrelated to the
#' outcome, and understates when neighbors in the order differ more than
#' units taken at random. With `minimum_replacement = "syg"` they apply
#' Sen-Yates-Grundy to those hits with the exact joint probabilities of
#' `pps_chromy`, which is design-unbiased and varies more from sample to
#' sample (see [as_svrepdesign()]). For
#' `pps_systematic_mr` the joint expected hits are exact. A pair
#' can have zero joint expected hits, and then no design-unbiased variance
#' estimator exists from one sample, so the with-replacement treatment
#' applies, with the frame-order caveat of the systematic stages
#' above. The weighted estimator of a total stays design-unbiased under both
#' methods. `survey::ppsmat()` does not apply, because a PMR matrix's
#' diagonal holds \eqn{E(n_i^2)}{E(n_i^2)} rather than
#' \eqn{E(n_i)}{E(n_i)}. Chauvet (2021) shows that, when no unit expects a
#' hit or more, Chromy's method draws the same design as pivotal sampling,
#' which gives exact results for that without-replacement design. Where
#' independent samples are feasible, `execute(reps = R)` with
#' `type = "random_groups"` repeats the selection itself, random start
#' included.
#'
#' # Balanced, spatial and custom methods
#'
#' Unconstrained `cube` is linearized with the high-entropy approximation,
#' which ignores the balancing. Balancing removes the variance an outcome
#' shares with the balancing variables, so the reported variance overstates,
#' the more so as the outcome follows them, and is close for an outcome
#' unrelated to them.
#' `as_svrepdesign(type = "gen_boot")` and `"fay_gen_rep"` use the
#' balancing variables with
#' `variance_options = list(balanced = "deville_tille")`, which estimates
#' the variance of a total calibrated on the balancing totals.
#' Bounded `cube`, `lpm2` and `scps` change pairwise selection beyond that
#' approximation, so linearization and [joint_expectation()] refuse them, and
#' `type = "subbootstrap"` gives a generic bootstrap, as does
#' `"mrbbootstrap"` when no size is given, and neither recreates the
#' constraints or the spatial algorithm. For `lpm2` and `scps`, the two
#' generalized types use the local mean form on the `spread` columns, and
#' for a bounded `cube` the forms of a `cube` stage, with the bound
#' categories among the balancing variables under
#' `balanced = "deville_tille"`, which needs more units than balancing
#' constraints. It assumes the balancing equations hold exactly, so for an
#' uncalibrated total it leaves out the variance of the landing phase and
#' understates, the more so as the outcome follows the balancing variables
#' (Breidt and Chauvet 2011). `balanced = "landing"` adds the variance the
#' landing phase gives the part of the outcome the balancing variables fit,
#' from redraws of the design on the frame. The flight phase keeps the
#' balancing totals fixed, so their covariance over the redraws is the
#' landing's (Breidt and Chauvet 2011 give the two phases as a martingale).
#' The combination is samplyr's own and has no published study. It can
#' still understate in a small sample, where the residual part is itself
#' low, and for an outcome far from linear in the balancing variables.
#'
#' `cube_wr` books the whole part of each unit's expected hits, and only
#' the hits beyond it vary. Linearization and the generic replicates treat
#' every hit as drawn with replacement, which counts the booked hits as
#' random and so overstates when units exceed one expected hit. The two
#' generalized types treat as random only the hits beyond the whole parts.
#' By default they read those hits as drawn with replacement, which ignores
#' the balancing and overstates as the outcome follows the balancing
#' variables. With `balanced = "deville_tille"` they read them through their
#' residuals on the balancing variables. Both treat those hits as
#' independent draws, which they are not, and the direction of that error
#' is not established. [joint_expectation()]
#' refuses the method, which has no known joint expected hits.
#'
#' A method registered with `sondage::register_method()` can declare a
#' `variance_family`: `"srs"` receives the equal-probability treatment,
#' `"pps_brewer"` Brewer's approximation, `"poisson"` the Poisson estimator
#' (and RWYB), `"wr"` the with-replacement treatment, and `"unsupported"` is
#' refused by linearization, leaving `type = "subbootstrap"`. The other
#' families get the treatment of the built-in methods of their class:
#' `"systematic"` that of `pps_systematic`, under `systematic_variance`,
#' `"balanced"` that of `cube`, `"spatial"` that of `lpm2`, and `"pmr"`
#' that of `pps_chromy`. A method drawn with both `aux` and `spread` is
#' refused by linearization and by the generalized types whatever its
#' family, since no variance of a sample both balanced and spread is
#' derived here, and `type = "subbootstrap"` gives a generic bootstrap.
#' A random-size
#' method with no declaration is refused, since its selections are not known
#' to be independent. A family this version of samplyr does not know is
#' refused when the design is built or read from a file
#' (`samplyr_error_unknown_variance_family`, or
#' `samplyr_error_design_file_unsupported` from a design file).
#' Its matrix for the joint-probability route is the one its `joint_fn`
#' returns, and a method registered without `joint_fn` has none.
#'
#' # Two-phase samples and occasions
#'
#' A materialized occasion is exported by ultimate clusters, whatever method
#' drew its master, and replicated the same way ([as_svydesign()]), and
#' [panel_assignment] gives the strata of a window of several occasions.
#'
#' In that export, a stage-1 unit taken with certainty, with a later stage
#' drawn inside it, represents itself. It is a stratum of its own, whose clusters are its
#' units of the next stage, since only they vary between samples. A unit of
#' a stratum taken as a census counts as taken with certainty, unless the
#' panels are assigned at stage 1, so that each occasion holds only some of
#' its units. A unit taken with certainty and nothing drawn inside it, a
#' stage-1 cluster with no later stage or an element, is the same in every
#' sample. It is a stratum of its own taken as a census, the one stratum
#' with a finite population correction, so it adds no variance. Leaving out
#' the correction elsewhere overstates the variance where a stratum's
#' sampling fraction is large.
#'
#' A one-stage master that took every unit, rotated by its panels, varies
#' only by which units an occasion holds. Within each quota block the
#' occasion draws its units without replacement, so the blocks are the
#' strata and the block sizes the correction, which gives the occasion's
#' variance exactly.
#'
#' [survey::twophase()] takes no `pps` specification, so a two-phase sample,
#' or an occasion exported with `method`, whose first phase was drawn with
#' unequal probabilities without replacement, or by `cube`, `pps_poisson` or
#' a spatial method, is refused, although its weights are exact. For a
#' variance, an ultimate-cluster design treating phase-1 units as drawn with
#' replacement leaves out phase 1's correction and overstates the variance,
#' the more so as phase 1's sampling fraction grows, and more again when
#' phase 2 was drawn across the phase-1 units, where little of the outcome's
#' variation lies between them. [as_svydesign()] gives the call. A
#' two-phase sample has a replicate export in three shapes, the subsample
#' within pools below, a second phase of a phase 1 fixed in one primary unit
#' (every stage taken for sure, which can be a census of its elements), and
#' random groups of a design executed whole with `reps`, a refused one
#' included ([as_svrepdesign()]).
#'
#' The three values of `method` estimate the phase-1 part of the variance
#' differently. `"full"` uses the probabilities stage by stage, from phase 1's
#' finite population corrections. `"approx"` and `"simple"` estimate it from the
#' phase-2 rows, weighting each phase-1 primary unit by its chance of entering
#' phase 2. That is exact when phase 2 takes whole phase-1 units or phase 1
#' selects elements. When phase 2 subsamples inside the units phase 1 selected,
#' the row's chance stands in for the unit's, which is one, and the phase-1 part
#' is overstated (`samplyr_warning_twophase_approx`). `"full"` cannot state the
#' probabilities of a phase 1 drawn with replacement above a later stage, unless
#' that stage took only certainty units, and is refused there. It is refused as
#' well when phase 2 subsamples inside clusters that phase 1's last stage drew
#' with replacement, where it understates the variance. A phase 2 drawn within
#' each hit is exported as one phase instead, as the last paragraph of this
#' section gives. In the second case, draw the units inside those clusters
#' as a stage of phase 1 first, with `add_stage() |> draw(frac = 1)`.
#'
#' Phase 2 is drawn from the phase-1 sample, so its joint inclusion
#' probabilities are computed there. A single-stage phase 2 drawn with
#' `pps_sampford`, `pps_cps`, `pps_brewer`, `pps_sps` or `pps_pareto` exports
#' with them under `method = "full"`, exact for Sampford, CPS and Brewer in
#' a small pool, and the high-entropy approximation otherwise. The
#' Horvitz-Thompson form
#' of that variance is unbiased but can be negative, and is unstable when
#' the outcome follows the size measure, so the export uses the
#' Sen-Yates-Grundy form for the phase-2 term, which is non-negative when
#' \eqn{\pi_i \pi_j \ge \pi_{ij}}{pi_i pi_j >= pi_ij} for every pair.
#' The high-entropy approximation can break that condition for a pair of
#' units with large chances. The phase-1 term keeps survey's
#' Horvitz-Thompson form, so the variance can still be negative in some
#' samples. The generalized replicate types of [as_svrepdesign()] use the
#' pair form for the phase-1 term by default, a different unbiased
#' estimator whose value differs from the one linearization gives on a given
#' sample. With `variance_options = list(twophase = "ht", psd = "refuse")`,
#' generalized replication targets the same variance form as linearization
#' when both routes use the same phase-specific variance terms. For a
#' positive semidefinite form, Fay's generalized replication and
#' `"gen_boot"` with `exact_vcov = TRUE` reproduce the target variance
#' for totals. Ordinary `"gen_boot"` approximates it with Monte Carlo error.
#' With `psd = "refuse"`, an indefinite form stops the export. The default
#' two-phase policy, `psd = "project"`, projects the form to a positive
#' semidefinite one and can increase the variance.
#' Systematic PPS stays refused, since its pair probabilities can
#' be zero, which biases the variance estimator under any matrix, and the
#' sampled matrix cannot show whether they are. So are a multi-stage phase 2
#' with an unequal-probability stage, `method = "approx"` or `"simple"`,
#' which drop the matrix, and any other unequal-probability, balanced or
#' spatial phase 2 (`samplyr_error_twophase_phase2_pps`).
#'
#' A clustered phase 1 with an equal-probability first stage does export.
#' A phase 2 drawn across the phase-1 units by class, as a plan of phase-2
#' rates describes, keeps the plan's size. Its linearized variance of a
#' total is unbiased over repeated samples but can be unstable in one, and
#' negative, the more so as the outcome's mean is large next to its spread,
#' and the export warns (`samplyr_warning_twophase_across_units`). A mean, a
#' ratio or a proportion is linearized on residuals from the estimate, which
#' removes the outcome's level, so estimate a total as the known population
#' size times the mean. Phase 2 drawn inside each phase-1 unit, with
#' `stratify_by(<unit>)` or by taking whole phase-1 units before sampling
#' inside them, does not have this instability, but each class of each unit
#' then rounds its own take. A phase-2 stratum holding one unit drawn from
#' several has no pair to compare, and survey's two-phase variance
#' overstates the variance of an outcome of one sign there
#' (`samplyr_warning_lonely_psu`), so draw at least two units in each. The
#' weights are exact in every case.
#'
#' The export computes the phase-1 part of the variance with each phase-1
#' stratum's own sample size, also when phase 2 keeps unequal shares of the
#' phase-1 strata. A phase 2 stratified across the phase-1 strata can give a
#' negative variance in some samples, since the Horvitz-Thompson form is not
#' guaranteed positive, and `method = "approx"` in [as_svydesign()] gives a
#' finite standard error there.
#'
#' A second phase drawn by equal probability within each final-stage pool of
#' phase 1, whose final stage draws elements by equal probability, is
#' exported as phase 1's multi-stage design with the smaller final take
#' ([as_svydesign()] states the shape). That is its exact design, so the
#' linearized variance keeps phase 1's corrections, where the
#' ultimate-cluster call would leave them out.
#'
#' # Generalized replicates
#'
#' The types `"gen_boot"` and `"fay_gen_rep"` of [as_svrepdesign()] start
#' from a variance estimator
#' \eqn{\hat V = u^\top \Sigma u}{V = u' S u}, with
#' \eqn{u_k = w_k y_k}{u_k = w_k y_k} on the sample's rows. Each stage
#' adds one term on its units within each stratum of each parent unit,
#' chosen from the stage's selection method:
#'
#' | Stage drawn with | Term on the stage's unit totals \eqn{z}{z} |
#' |---|---|
#' | `srswor`, `systematic` | \eqn{(1 - f)\, n/(n-1) \sum_k (z_k - \bar z)^2}{(1 - f) n/(n - 1) sum_k (z_k - mean(z))^2} |
#' | `srswr`, `pps_multinomial` | \eqn{n/(n-1) \sum_k (z_k - \bar z)^2}{n/(n - 1) sum_k (z_k - mean(z))^2}, over the draws |
#' | `bernoulli`, `pps_poisson` | \eqn{\sum_k (1 - \pi_k) z_k^2}{sum_k (1 - pi_k) z_k^2} |
#' | `pps_cps`, `pps_sampford` | Sen-Yates-Grundy, \eqn{\tfrac12 \sum_{k \ne l} (\pi_k \pi_l - \pi_{kl}) / \pi_{kl}\, (z_k - z_l)^2}{(1/2) sum_{k != l} (pi_k pi_l - pi_kl) / pi_kl (z_k - z_l)^2} |
#' | `pps_brewer`, `pps_sps`, `pps_pareto`, `pps_systematic`, `cube` | Brewer's approximation, \eqn{n/(n-1) \sum_k (1 - \pi_k)(z_k - \bar z)^2}{n/(n - 1) sum_k (1 - pi_k)(z_k - mean(z))^2} |
#' | `systematic`, `pps_systematic` with `systematic = "sd1"` | \eqn{n/(2(n-1)) \sum_{k=2}^{n} c_k (z_k - z_{k-1})^2}{n/(2(n - 1)) sum_{k=2..n} c_k (z_k - z_{k-1})^2}, in the sampler's order |
#' | the same with `systematic = "sd2"` | \eqn{\tfrac12 \sum_{k=1}^{n} c_k (z_k - z_{k-1})^2}{(1/2) sum_{k=1..n} c_k (z_k - z_{k-1})^2}, with \eqn{z_0 = z_n}{z_0 = z_n} |
#' | `cube` with `balanced = "deville_tille"` | \eqn{\sum_k c_k (z_k - a_k^\top \hat b)^2}{sum_k c_k (z_k - a_k' b)^2}, the residuals of \eqn{z}{z} on \eqn{a_k = x_k / \pi_k}{a_k = x_k / pi_k} |
#' | `cube` with `balanced = "landing"` | The same plus \eqn{\hat b^\top V \hat b}{b' V b}, \eqn{V}{V} the covariance of the balancing totals over redraws on the frame |
#' | `lpm2`, `scps` | Local mean, \eqn{\sum_k \tfrac{n_k}{n_k - 1} (z_k - \bar z_{(k)})^2}{sum_k n_k/(n_k - 1) (z_k - mean of z over N_k)^2} |
#' | `pps_chromy`, `pps_systematic_mr` | \eqn{m/(m-1) \sum_k (\bar z_k - \bar z)^2}{m/(m - 1) sum_k (zbar_k - mean(zbar))^2}, over the \eqn{m}{m} units holding an extra hit |
#' | the same with `minimum_replacement = "brewer"` | \eqn{m/(m-1) \sum_k (1 - f_k)(\bar z_k - \bar z)^2}{m/(m - 1) sum_k (1 - f_k)(zbar_k - mean(zbar))^2} |
#' | `pps_chromy` with `minimum_replacement = "syg"` | Sen-Yates-Grundy on \eqn{\bar z_k}{zbar_k} over the same units, with \eqn{f_k}{f_k} for \eqn{\pi_k}{pi_k} |
#'
#' In the successive differences, \eqn{c_k = 1 - (\pi_k + \pi_{k-1})/2}{c_k = 1 - (pi_k + pi_{k-1})/2},
#' which is \eqn{1 - f}{1 - f} at equal probabilities.
#'
#' In the Deville-\enc{Tillé}{Tille} form, \eqn{x_k}{x_k} holds the
#' balancing variables with the unit's probability as the size constraint,
#' \eqn{c_k = (1 - \pi_k)\, n / (n - q)}{c_k = (1 - pi_k) n / (n - q)} for
#' \eqn{q}{q} independent constraints, and \eqn{\hat b}{b} is the
#' regression coefficient weighted by \eqn{c_k}{c_k}. A stratified cube is
#' one draw over its strata, so its term spans them with one size
#' constraint per stratum (Chauvet 2009).
#'
#' The local mean form (\enc{Grafström}{Grafstrom} and Schelin 2014)
#' compares each unit with the mean over \eqn{N_k}{N_k}, the unit and its
#' nearest sampled neighbors on the `spread` columns, \eqn{n_k}{n_k} units
#' in all. Distances are Euclidean on those columns as the sample holds
#' them, the metric of the draw, and a stratum with fewer units than
#' `neighbors` uses those it has. The form leaves out the factor
#' \eqn{1 - \pi_k}{1 - pi_k} of sampling without replacement, so it
#' overstates for an outcome with no spatial structure.
#'
#' A minimum-replacement stage hits unit \eqn{k}{k} the whole part
#' \eqn{a_k}{a_k} of its expected hits
#' \eqn{\mu_k = a_k + f_k}{mu_k = a_k + f_k}, or once more with probability
#' \eqn{f_k}{f_k}. The extra hits are a sample of fixed size without
#' replacement, and the stage's term is over the units holding one, each
#' entering with \eqn{\bar z_k}{zbar_k}, the mean of its hits' totals. A
#' stratum whose expected hits are all whole has no term. In the exact
#' form, the joint probabilities of the extra hits follow from the joint
#' expected hits,
#' \eqn{\pi_{kl} = E(n_k n_l) - a_k a_l - a_k f_l - a_l f_k}{pi_kl = E(n_k n_l) - a_k a_l - a_k f_l - a_l f_k}.
#' A stratum where a single unit holds an extra hit has no other to compare
#' it with. The number of extra hits of a stratum is the sum of its
#' fractional parts \eqn{f_k}{f_k}, so the frame decides which strata these
#' are. Under `"approximate"` and `"brewer"` every hit of such a stratum is
#' treated as a draw with replacement, which counts the hits of the whole
#' parts as random, and the replication record counts those strata. The exact
#' form is refused there.
#'
#' A `cube_wr` stage also gives unit \eqn{k}{k} the whole part of its
#' expected hits, and any number of hits beyond it. Its term is over those
#' extra hits, each a draw of its own with the value
#' \eqn{z_k = y_k / \mu_k}{z_k = y_k / mu_k}. With \eqn{m}{m} extra hits in
#' a stratum, the default form is
#' \eqn{m/(m-1) \sum (z_i - \bar z)^2}{m/(m - 1) sum (z_i - mean(z))^2},
#' the with-replacement estimator, which ignores the balancing. With
#' `balanced = "deville_tille"` it is
#' \eqn{m/(m-q) \sum e_i^2}{m/(m - q) sum e_i^2}, with \eqn{e_i}{e_i} the
#' residuals of the \eqn{z_i}{z_i} on a constant and the balancing
#' variables over \eqn{\mu_k}{mu_k}, of rank \eqn{q}{q}
#' (`samplyr_error_variance_balanced_rank` when \eqn{m \le q}{m <= q}).
#' Both treat the extra hits as independent draws, which they are not, and
#' the direction of that error is not established. A stratum with one
#' extra hit treats every hit as a draw, and is counted in the replication
#' record, and `balanced = "landing"` is refused for the method.
#'
#' The Sen-Yates-Grundy terms use the exact joint inclusion
#' probabilities \eqn{\pi_{kl}}{pi_kl} of the stage, so the sample must be executed with
#' `frame_digest = "full"` (`samplyr_error_variance_joint_unavailable`
#' otherwise). A stratum of a `pps_brewer` stage has exact joint
#' probabilities too with two draws left after its certainty units
#' (Brewer 1975), or when it is small enough to enumerate, and then takes
#' Sen-Yates-Grundy when the sample was executed with
#' `frame_digest = "full"`. Without that record, and in a larger stratum,
#' the stage keeps Brewer's approximation. The `pps_brewer` entry of
#' `variance_options` in [as_svrepdesign()] fixes the form either way.
#' Brewer's approximation is the estimator of the linearized export's
#' default treatment, and `systematic` and `pps_systematic` stages
#' carry the `systematic_variance` policy as in the other types. A method
#' registered with [sondage::register_method()] follows its declared
#' `variance_family`. A `cube` stage with [bound()] categories takes the
#' forms of a `cube` stage, and `"deville_tille"` adds the indicator of
#' every bound category to its balancing variables, treating each count
#' bound as a balancing equation. A registered method taking both `aux`
#' and `spread`, and successive differences at a `pps_systematic_mr` stage
#' are refused (`samplyr_error_variance_method_unsupported`), and so is a
#' stratum with one sampled unit not taken with certainty
#' (`samplyr_error_variance_singleton`). At an element stage where a unit
#' can be hit twice, the hits of one unit are told apart from two units by
#' the frame digest (`samplyr_error_variance_hits_untraced` without one).
#'
#' A stage below the first enters with the multiplier
#' \eqn{\pi_{Ii}}{pi_Ii}, the product of the upper stages' probabilities
#' of its parent unit (\enc{Särndal}{Sarndal}, Swensson and Wretman 1992,
#' Result 4.3.1). A unit taken with certainty has no term of its own and
#' passes a multiplier of one down. A stage drawn with replacement passes
#' zero, since its term already holds the stages below it. Under minimum
#' replacement every hit draws its own lower stages, and a hit of a unit
#' with \eqn{n_k}{n_k} hits passes \eqn{1 - 1/n_k^2}{1 - 1/n_k^2} when the
#' unit holds an extra hit and one otherwise,
#' \eqn{1 - (1 - f_k)/n_k^2}{1 - (1 - f_k)/n_k^2} under Brewer's
#' approximation, or
#' \eqn{1 - f_k (1 - f_k) / ((a_k + 1) \mu_k)}{1 - f_k (1 - f_k) / ((a_k + 1) mu_k)}
#' in the exact form. A selected unit
#' with nothing below it stays in its stratum as a total of zero.
#'
#' With \eqn{\Sigma = B B^\top}{S = B B'} and \eqn{e^{(r)}}{e_r} the draws of
#' replicate \eqn{r}{r}, the factors are
#' \eqn{a^{(r)} = 1 + B e^{(r)} / \tau}{a_r = 1 + B e_r / tau}. For
#' `"gen_boot"` the draws are standard normal, or with `exact_vcov = TRUE`
#' the rows of one matrix with centered orthogonal rows, and the scale is
#' \eqn{\tau^2 / R}{tau^2 / R} (\eqn{\tau^2 / (R - 1)}{tau^2 / (R - 1)}
#' with `mse = FALSE`). For `"fay_gen_rep"` they are the rows of a
#' Hadamard matrix of order \eqn{K}{K} above the rank, divided by
#' \eqn{\sqrt K}{sqrt(K)}, and the scale is \eqn{\tau^2}{tau^2}. With
#' `tau = "auto"`, \eqn{\tau}{tau} is the smallest value of at least 1 that
#' keeps every factor of a row of positive weight at or above 0.01, as
#' Beaumont and Patak (2012) propose, so no replicate weight is negative.
#' The rank that `max_rank` bounds counts the columns of \eqn{B}{B}, which
#' for SD2 is one more per stratum than the matrix rank.
#'
#' A second phase drawn within phase 1's final pools is exported as one
#' phase with a smaller final take, as the other types treat it. Another
#' second phase of one stage, drawn from phase 1's rows by SRSWOR,
#' Bernoulli, Poisson PPS or a PPS method with joint probabilities, takes
#' the two-phase form
#' \eqn{\Sigma = \Sigma_1|_{s_2} \circ C + \Sigma_2}{S = S1|s2 (.) C + S2},
#' with \eqn{C_{kl} = q_k q_l / q_{kl}}{C_kl = q_k q_l / q_kl} for the
#' phase-2 probabilities given phase 1 (\enc{Särndal}{Sarndal}, Swensson and
#' Wretman 1992, sec. 9.3), unbiased for the double-expansion total. With a
#' Poisson or Bernoulli second phase it is positive semidefinite whenever
#' the first phase's form has a diagonal of at most one, which holds for
#' its HT forms. Otherwise it can be indefinite on some samples, as with a
#' stratified first phase and a second phase stratified across its strata.
#'
#' A second phase of fixed size therefore takes another unbiased form by
#' default (`twophase = "syg"`). A first-phase term that compares its
#' units is a sum over pairs,
#' \eqn{\sum_{k<l} \omega_{kl} (z_k - z_l)^2}{sum_{k<l} w_kl (z_k - z_l)^2},
#' and its estimator from the second-phase sample divides each pair by
#' \eqn{q_{kl}}{q_kl} (Hidiroglou, Rao and Haziza 2009). It has the
#' off-diagonal entries of the form above and the diagonal
#' \eqn{q_k^2 \sum_{l \ne k} \omega_{kl} / q_{kl}}{q_k^2 sum_{l != k} w_kl / q_kl}
#' in place of \eqn{q_k \Sigma_{1,kk}}{q_k S1_kk}, and it is positive
#' semidefinite whenever the pair weights are nonnegative. The two forms
#' are the same estimator for SRSWOR at both phases. A term takes pairs
#' when its kernel vanishes on constants and the second phase samples the
#' term's own units, one to one. A stage-1 term over clusters, under a
#' second phase of elements inside them, takes a generalized pair form: its
#' pairs, each divided by \eqn{q_{kl}}{q_kl}, plus its row sums over the
#' first phase, each divided by \eqn{q_k}{q_k}, which is unbiased and does
#' not need the term to vanish on constants. Its pairs inside one cluster
#' weigh negatively, so the sum can be indefinite, and it is then projected
#' unless `psd = "refuse"`, which raises the variance a little; for that
#' reason [variance_estimators()] calls this shape approximate.
#' `attr(design, "samplyr_replication")$twophase` is `"syg"` when every
#' term takes pairs, `"ht"` when none does, as under `twophase = "ht"`, and
#' `"mixed"` otherwise. A second-phase unit can hold whole units of a
#' first-phase stage, whose term is then scaled by the unit's
#' \eqn{q_k}{q_k}, since two of its rows are selected together.
#'
#' A second phase drawn in several stages takes the same first-phase part,
#' read on pairs of its rows with each pair's probability in closed form,
#' and adds the multistage form of the second phase alone, on the first
#' phase's rows as its frame. Its stages are drawn by SRSWOR, or a method
#' declaring the `"srs"` family, with strata at its first stage only and
#' rows at its last.
#'
#' A spatially balanced or balanced second phase (`lpm2`, `scps`, `cube`,
#' or a method registered with the `"spatial"` or `"balanced"` family) has
#' no known pairwise probabilities. Its first-phase part reads its pairs as
#' drawn independently, and it adds its own form, built on the first
#' phase's rows as for one phase: the local mean form, or Brewer's
#' approximation or the Deville-\enc{Tillé}{Tille} form under `balanced`.
#' It is approximate as that form is. A bounded `cube` second phase is
#' refused.
#'
#' A materialized occasion takes this form with its master as the first
#' phase. Given the quotas of its panel assignment, an occasion activates a
#' simple random sample of the assignment units of each block, so the
#' second phase is SRSWOR stratified by block, and a block taken whole adds
#' nothing. With `twophase = "ht"` the estimator is the one
#' `as_svydesign(method = "full")` gives where that export exists, and it
#' follows the master's own form for the methods that export refuses.
#'
#' Any other second phase of several stages, a second-phase unit that cuts
#' across the units of a first-phase stage, three or more phases, a window of
#' several occasions and settled reserves are refused
#' (`samplyr_error_genrep_unsupported`,
#' `samplyr_error_survey_multiphase_unsupported`). Shared weights replicate
#' their source, a two-phase source included, and carry the replicates
#' through the share operator.
#'
#' With a `seed` in `variance_options`, the `"gen_boot"` factors of a
#' two-phase sample are built
#' on those of its first phase. A second-phase row takes the factor of its
#' first-phase row plus an independent part for the second phase. In a
#' second-phase stratum of fixed size, the mean of those first-phase
#' factors over the stratum's second-phase units is replaced by their mean
#' over all its first-phase units. Such a stratum estimates its count as
#' the first phase does, and the replicates then do too. The variance of a
#' second-phase total is unchanged unless a part is projected, as below,
#' and the first phase exported with the
#' same seed, `replicates` and options has matched columns, so a
#' calibration of the second phase on first-phase estimates can be
#' recomputed in every replicate, for instance by
#' `svrep::calibrate_to_sample()` with
#' `control_col_matches = seq_len(replicates)`. The two exports can take
#' different `tau`, so their columns match in their deviations times the
#' square root of each design's `scale`, which `svrep` accounts for.
#' Replicating the first phase alone and restricting it to the
#' second-phase rows understates the variance of such an estimator as the
#' first-phase fraction grows (Kim and Yu 2011).
#'
#' The construction exists for a Bernoulli or Poisson second phase and for
#' an SRSWOR second phase. The independent part has the covariance of the
#' two-phase form less the mapped first-phase form. That difference is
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
#' @references
#' Beaumont, J.-F. and Patak, Z. (2012). On the generalized bootstrap for
#' sample surveys with special attention to Poisson sampling.
#' *International Statistical Review*, 80(1), 127-148.
#'
#' Berger, Y.G. (2004). A simple variance estimator for unequal probability
#' sampling without replacement. *Journal of Applied Statistics*, 31,
#' 305-315.
#'
#' Breidt, F. J. and Chauvet, G. (2011). Improved variance estimation for
#' balanced samples drawn via the cube method. *Journal of Statistical
#' Planning and Inference*, 141(1), 479-487.
#' \doi{10.1016/j.jspi.2010.06.022}
#'
#' Brewer, K.R.W. (1975). A simple procedure for sampling
#' \eqn{\pi}{pi}pswor. *Australian Journal of Statistics*, 17(3), 166-172.
#'
#' Brewer, K.R.W. and Donadio, M.E. (2003). The high entropy variance of the
#' Horvitz-Thompson estimator. *Survey Methodology*, 29(2), 189-196.
#'
#' Chauvet, G. (2009). Stratified balanced sampling. *Survey Methodology*,
#' 35(1), 115-119.
#'
#' Chauvet, G. (2021). A note on Chromy's sampling procedure. *Journal of
#' Survey Statistics and Methodology*, 9(5), 1050-1061.
#' \doi{10.1093/jssam/smaa025}
#'
#' Chromy, J.R. (2009). Some generalizations of the Horvitz-Thompson
#' estimator. *Proceedings of the Survey Research Methods Section, American
#' Statistical Association*, 217-227.
#'
#' Chromy, J.R. (2010). Horvitz-Thompson variance weights: exact vs.
#' approximate. *Proceedings of the Survey Research Methods Section,
#' American Statistical Association*, 4808-4816.
#'
#' Cochran, W.G. (1977). *Sampling Techniques*. 3rd edition. Wiley.
#'
#' \enc{Grafström}{Grafstrom}, A. and Schelin, L. (2014). How to select
#' representative samples. *Scandinavian Journal of Statistics*, 41(2),
#' 277-290.
#'
#' Hansen, M.H. and Hurwitz, W.N. (1943). On the theory of sampling from
#' finite populations. *Annals of Mathematical Statistics*, 14(4), 333-362.
#' \doi{10.1214/aoms/1177731356}
#'
#' \enc{Hájek}{Hajek}, J. (1964). Asymptotic theory of rejective sampling with
#' varying probabilities from a finite population. *Annals of Mathematical
#' Statistics*, 35(4), 1491-1523.
#'
#' Hidiroglou, M. A., Rao, J. N. K. and Haziza, D. (2009). Variance
#' estimation in two-phase sampling. *Australian & New Zealand Journal of
#' Statistics*, 51(2), 127-141. \doi{10.1111/j.1467-842X.2008.00532.x}
#'
#' Kim, J. K. and Yu, C. L. (2011). Replication variance estimation under
#' two-phase sampling. *Survey Methodology*, 37(1), 67-74.
#'
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992). *Model Assisted
#' Survey Sampling*. Springer.
#'
#' Valliant, R., Dever, J.A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*. 2nd edition. Springer.
#'
#' Wolter, K.M. (2007). *Introduction to Variance Estimation*. 2nd edition.
#' Springer.
#'
#' @seealso [as_svydesign()], [as_svrepdesign()], [joint_expectation()],
#'   [selection_methods]
#'
#' @family reference topics
#' @name variance_estimation
NULL
