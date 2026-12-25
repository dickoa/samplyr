#' Variance estimation by selection method
#'
#' Which variance estimator each export function uses for a sample, how exact it
#' is, and what stops the export. Every method in [selection_methods] draws a
#' sample, but not every method has an exact variance estimator in the survey
#' framework.
#'
#' A sample is passed to `survey` in five ways. Use
#' [variance_estimators()] to check which ones a design or an executed
#' sample supports.
#' - Linearization, with [as_svydesign()]. Brewer's approximation is used
#'   for fixed-size PPS stages drawn without replacement unless `pps` is
#'   supplied. For a single-stage sample, the approximation
#'   is replaced by a matrix from [joint_expectation()] passed as
#'   `pps = survey::ppsmat()`.
#' - The generic replicate types of [as_svrepdesign()] (`"JK1"`, `"JKn"`,
#'   `"BRR"`, `"Fay"` and the bootstraps), which resample first-stage
#'   units.
#' - The Rao-Wu-Yue-Beaumont bootstrap (RWYB) of svrep, with
#'   `type = "rwyb"`, which uses the probabilities of every stage.
#' - The generalized replicates, `type = "gen_boot"` or `"fay_gen_rep"`,
#'   whose covariance is the sample's own variance estimator, one term per
#'   stage.
#' - Random groups, `type = "random_groups"`, from independent samples
#'   drawn with `execute(reps = R)`.
#'
#' The book *Survey Sampling Design with R* gives the formulas of the
#' variance forms and compares the methods, as listed under See Also.
#'
#' # Method families and their variance estimators
#'
#' Each entry gives the first-order values of a method, the joint
#' quantities that [joint_expectation()] returns, and the variance routes.
#' - `srswor`: exact inclusion probabilities. The joint probabilities
#'   follow from the SRS formulas and are not returned. SRS with a finite
#'   population correction, the generic replicates or RWYB.
#' - `srswr`, `pps_multinomial`: exact expected hits, and exact joint
#'   expected hits for `pps_multinomial`. Each draw is read as a draw with
#'   replacement, with the generic replicates or RWYB.
#' - `systematic`, `pps_systematic`: exact inclusion probabilities, and
#'   for `pps_systematic` an exact joint matrix for the frame order, with
#'   possible zero pairs. The SRS approximation or Brewer's approximation,
#'   under `systematic_variance`.
#' - `bernoulli`, `pps_poisson`: exact independent inclusion
#'   probabilities. The Poisson variance of a single stage, RWYB or the
#'   generalized replicates.
#' - `pps_brewer`, `pps_cps`, `pps_sampford`: exact inclusion
#'   probabilities. The joint probabilities are exact for CPS and Sampford,
#'   and for Brewer with two draws per pool or in a pool small enough to
#'   enumerate. Brewer's approximation by default, a joint matrix, or the
#'   replicates.
#' - `pps_sps`, `pps_pareto`: approximate inclusion probabilities, and
#'   joint probabilities from the high-entropy approximation. Brewer's
#'   approximation or the generic replicates.
#' - `pps_chromy`, `pps_systematic_mr`: exact expected hits and exact joint
#'   expected hits, with possible zero pairs for `pps_systematic_mr`. See
#'   the section "Minimum replacement".
#' - `cube` without bounds: exact inclusion probabilities, and joint
#'   probabilities from the high-entropy approximation. An approximate
#'   linearization or the replicates.
#' - `cube_wr`, `cube` with `bound()`, `lpm2`, `scps`: exact first-order
#'   values and no joint quantities. See the section "Balanced, spatial
#'   and custom methods".
#'
#' Exact first-order values do not imply an exact variance estimator, or
#' the nominal coverage of an interval, because the distribution of a PPS
#' total estimator can be skewed in a finite sample.
#' `vignette("survey-analysis")` shows a log-scale interval for a strictly
#' positive domain total.
#'
#' # Linearization with Brewer's approximation
#'
#' Fixed-size PPS stages drawn without replacement (`pps_brewer`,
#' `pps_systematic`, `pps_cps`, `pps_sampford`, `pps_sps`, `pps_pareto`)
#' are linearized by default with Brewer's approximation (`pps = "brewer"`
#' in `survey`), which computes the joint inclusion probabilities from the
#' marginal ones (Berger 2004). The name refers to the variance estimator,
#' not to the selection algorithm, so a Sampford sample has the same
#' default. Its accuracy depends on the design and on the population.
#' [as_svydesign()] describes each value of `pps`.
#'
#' # Linearization with joint probabilities
#'
#' A matrix from [joint_expectation()] is exact for CPS, Sampford, systematic
#' PPS and Poisson selection, and for Brewer's method in the pools described
#' under "Method families and their variance estimators". The high-entropy
#' approximation is used for Brewer in a larger pool, SPS, Pareto and `cube`
#' without bounds (\enc{Hájek}{Hajek} 1964; Brewer and Donadio 2003).
#'
#' [as_svydesign()] gives the rules for exporting a matrix. A systematic PPS
#' matrix often has zero pair probabilities, for which no
#' design-unbiased variance estimator exists. A matrix computed on the
#' sample cannot show that every pair of the population is positive, so
#' supplying one for systematic PPS gives a warning.
#'
#' # Replicate weights
#'
#' The generic types include the later stages only through the totals of
#' the first-stage units. `"mrbbootstrap"` uses the
#' sampling fraction of every stage drawn with equal probabilities, and
#' does not support a stage drawn with unequal probabilities without
#' replacement. RWYB uses the probabilities of every stage for SRS, draws
#' with replacement, Poisson selection and PPS without replacement, the
#' last with approximate joint probabilities. None of these types
#' reproduces ordering, balancing, spatial spreading or bounds.
#'
#' The generalized types keep the exact first-stage term of a multi-stage CPS
#' or Sampford sample, which the joint-probability route, limited to stage 1,
#' does not do.
#'
#' With `"random_groups"`, the replicates are independent samples of the
#' whole design, so their spread estimates the variance for any selection
#' method, ordering, balancing and systematic starts included, with R - 1
#' degrees of freedom (Wolter 2007, ch. 2).
#'
#' # Systematic stages
#'
#' `systematic` stages are linearized with the SRSWOR estimator, and
#' `pps_systematic` stages with Brewer's approximation. An
#' equal-probability systematic draw with an integer interval k has only k
#' possible samples in each stratum, and in general a systematic draw has
#' few possible samples, so one sample cannot estimate its variance without an assumption on the frame
#' order (Wolter 2007, ch. 8). The approximations are close when the order
#' is unrelated to the outcome. They overstate the variance when the order
#' follows a trend in the outcome, and can understate it severely when a
#' periodicity of the frame matches the interval. The generic replicate
#' types share these errors, and `"random_groups"` does not, because each
#' replicate has its own random start.
#'
#' Both export functions warn once about these stages, and `systematic_variance
#' = "approximate"` accepts the approximation without the warning. A census
#' stage is exempt, and so is a stage with one unit drawn in each pool, where
#' the frame order does not affect the probability of each unit. A
#' `pps_systematic` first stage exported by [as_svydesign()] with a `pps` object
#' supplied by the user is exempt as well.
#'
#' The generalized types can use successive differences instead, with
#' `variance_options = list(systematic = "sd1")` or `"sd2"` (Wolter 2007,
#' ch. 8; Ash 2014). In these forms, the units are in the order
#' of the sampler, recorded on the sample. They follow a smooth order more
#' closely than the SRS approximation, but understate the variance of a
#' frame sorted along a trend, and a periodicity remains undetected, so
#' the warning remains.
#'
#' `pps_systematic_mr` stages are exported as drawn with replacement, with no
#' finite population correction, and give the same warning. The approximation
#' can overstate or understate the variance, depending on the frame order. A
#' target of N hits or more counts draws, not units selected with certainty, so
#' it does not make the stage a census. A stage where a certainty rule selected
#' every unit is a census, with no variance and no warning.
#'
#' # Certainty units
#'
#' Under linearization, the units with inclusion probability one at a
#' stage exported with Brewer's approximation form a take-all stratum
#' within the strata and parent units of the stage, however they reached
#' probability one, balanced designs included. This stratum is a census,
#' with no variance and no degrees of freedom (Cochran 1977, sec. 5.8).
#' Random-size designs keep the Poisson form. RWYB gives a certainty unit
#' the factor one.
#'
#' The generic replicate types make a certainty PSU its own stratum and
#' resample the stage-2 units of each of its strata as drawn with
#' replacement, which omits the stage-2 correction 1 - f. When stage
#' 2 drew the stratum with equal probabilities without replacement and no
#' later stage samples inside its units, [as_svrepdesign()] scales the
#' deviations of the replicate weights from the full-sample weight by the
#' square root of 1 - f. The jackknife and balanced types then give the
#' stratum's variance of a total without replacement exactly, and
#' `"subbootstrap"` gives it in expectation. A stratum with a unit sampled below
#' it, or a PPS stage 2, keeps the reading with replacement, which tends
#' to overstate its contribution, with a warning.
#'
#' Splitting out certainty units can leave a stratum with one probability
#' unit, whose variance cannot be estimated. [as_svydesign()] then warns,
#' and `options(survey.lonely.psu = "adjust")` or variance strata declared
#' with `stratify_by()` give a variance. RWYB stops with an error on such a
#' stratum, unless the stage is Poisson or `lonely.psu = "certainty"` is
#' given at the final stage. `"bootstrap"` stops on a first-stage stratum
#' with one sampled unit, and `"mrbbootstrap"` on one at any stage,
#' regardless of `survey.lonely.psu`, because their resampling keeps such a
#' unit in every replicate.
#'
#' A certainty PSU with one unit at stage 2 is such a stratum. `"JKn"`,
#' `"BRR"`, `"Fay"`, the three bootstraps and RWYB then stop with an error,
#' and `options(survey.lonely.psu = "adjust")` is accepted by `"JKn"`. To
#' avoid this under every type, draw at least two stage-2 units in every
#' PSU that can be selected with certainty.
#' `frame_summary(design, frame, stages = 1)` gives those PSUs before
#' selection, in `n_certainty`.
#'
#' The ultimate-cluster export of [as_svydesign()] with `stages = 1` keeps
#' the strata and units of the first stage. A primary unit with
#' probability 1, by a certainty rule or because its stratum was selected
#' in full, is not a draw there.
#' - When two units or more were drawn inside it at the next stage, it is a
#'   separate stratum whose next-stage units are the clusters.
#' - When there is no random sampling below that unit, it is a separate
#'   census stratum and adds no variance.
#' - When a single unit was drawn inside it at the next stage, such as one
#'   household in a certainty EA, it remains a draw of its stratum, and the
#'   spread between the units of that stratum stands for the variance below
#'   it, with a message.
#'
#' A stage drawn with replacement has no such units, even where a unit
#' expects one hit or more.
#'
#' # Variance strata
#'
#' Variance strata group design strata for the variance only, when a stage has
#' too few units to estimate the variance within a stratum. They are declared
#' with `stratify_by(variance_strata = )`, or recorded in `.variance_stratum_1`
#' from a certainty plan solved with `svyplan::n_alloc_joint(n_psu_per_zone =
#' 1)`, which draws one PSU per zone and collapses zones, possibly across
#' strata, before selection (Valliant, Dever and Kreuter 2018, sec. 15.5.3).
#' This is the collapsed strata estimator (Wolter 2007, sec. 2.5).
#'
#' The groups are read by the same rule in every export. A unit selected with
#' certainty, in a stratum selected in full included, remains a separate stratum
#' and keeps the variance of its later stages. The other units of a variance
#' stratum formed by collapsing several strata or zones are read as drawn with
#' replacement, with no finite population correction and no term for the stages
#' below, whose variance is in the unit totals. A variance stratum equal to one
#' design stratum has the design's form and correction. [variance_estimators()]
#' reports a stage with collapsed strata as approximate under every type.
#'
#' Linearization and the generalized replicates accept collapsed strata
#' and variance strata of one design stratum in the same stage. `"BRR"`
#' and `"Fay"` require an even number of drawn units in every variance
#' stratum. `"JKn"`, `"auto"` and `"bootstrap"` apply one form of
#' correction per stage, so they stop with an error when some strata of a
#' stage are collapsed and the others keep their correction. RWYB
#' requires every unit of the stage outside certainty to be in a collapsed
#' stratum. The `pps` argument is not accepted for a stage with collapsed
#' strata, because a joint matrix does not describe units read as drawn
#' with replacement. `"random_groups"` needs no variance strata.
#'
#' Declared variance strata apply at any stage of a single-phase sample.
#' At a later stage, they group the strata within each parent unit. The
#' generic types resample stage 1 and the next-stage units of a certainty
#' PSU, so they use the variance strata of a later stage under such a PSU
#' only. Variance strata cannot be declared for a second phase, an
#' occasion or window, a frame stack, shared weights or a finalized
#' reserve.
#'
#' # Selected units with no lower-stage units
#'
#' A unit accepted by `on_empty` with no units selected below it has a zero
#' total, but no row, and `survey` counts units from rows. A primary unit with
#' no row would drop its zero total from the variance between primary units,
#' which would then be understated. The export functions add zero rows for it
#' instead, one per empty unit and per hit. A zero row has the values of its
#' unit at the stages above, frame variables included, and below them a single
#' unit selected in full, so it adds no lower-stage variance. Its weight is 0,
#' so totals and counts are unchanged. Its `.sample_id` and its analysis
#' variables are `NA`, so estimates need `na.rm = TRUE`, which keeps the row in
#' the variance:
#' ```r
#' svy <- as_svydesign(sample)
#' survey::svymean(~income, svy, na.rm = TRUE)
#' ```
#'
#' Every route of [as_svydesign()] and [as_svrepdesign()] includes the zero
#' rows, RWYB, shared weights, two phases and occasions included. Under
#' `on_empty = "warn"`, the export functions warn and give the number of
#' rows added.
#'
#' Zero rows meet three limits of `survey`.
#' - `survey::degf()` omits rows of weight 0, so it counts one
#'   primary unit fewer per empty one, which widens an interval.
#' - `survey::calibrate()` does not accept a row of weight 0 in a
#'   linearized design. `survey::postStratify()` and `survey::rake()` on
#'   either design, and `survey::calibrate()` on a replicate design, work
#'   once the calibration variables have a value on the zero rows. Any
#'   value can be used, because the weight is 0.
#' - `survey::twophase()` treats every phase-1 row as a unit that phase 2 could
#'   select. [as_svydesign()] stops with an error on a two-phase export where
#'   this stops `survey`: when phase 2 lies in one primary unit and every other
#'   one is empty, when phase 2 selects every unit it can draw with joint
#'   probabilities, and when a zero row has a phase-2 stratum value that no
#'   phase-2 row has. Totals and means from `.weight` are still valid.
#'
#' An empty unit below the first stage, in a primary unit that has rows, has no
#' zero row, because a household with no eligible member is the usual case and
#' its sample must be calibrated. The total of its primary unit is correct, and
#' the empty unit is left out of the variance within that primary unit, which
#' matters only at large first-stage sampling fractions.
#' `as_svydesign(sample, empty_units = "all")` adds a zero row for it, and the
#' generic replicate types add one when the primary unit is selected with
#' certainty, because they resample the units below it. RWYB and
#' `"mrbbootstrap"` resample every stage, so they give such a unit a zero row
#' too, as RWYB does for a unit in which a later Poisson stage selected
#' nothing. That requires the record of empty units written by [execute()],
#' which a sample rebuilt from another does not
#' have.
#'
#' # Random-size Poisson methods
#'
#' `bernoulli` and `pps_poisson` select units independently, so the sample size
#' is random and Brewer's approximation would understate the variance. A
#' single-stage design, or one with one row per sampled cluster, is exported
#' with `survey::poisson_sampling()`, the Horvitz-Thompson Poisson variance
#' (\enc{Särndal}{Sarndal}, Swensson and Wretman 1992, sec. 3.5). A multi-stage
#' design with a Poisson stage, or a clustered one with several rows per
#' cluster, requires `type = "rwyb"`, `"gen_boot"` or `"fay_gen_rep"`,
#' because linearization and the generic types can leave out the variance of
#' the random size.
#'
#' # Minimum replacement
#'
#' `pps_chromy` and `pps_systematic_mr` give each unit `floor(E(K_i))` or
#' `ceiling(E(K_i))` hits, which is neither with nor without replacement.
#' Following Chromy (2009), linearization and the generic replicate types
#' read both as drawn with replacement, with no finite population
#' correction and no `pps` argument (Hansen and Hurwitz 1943). RWYB does
#' not support them. For `pps_chromy`, this reading can overstate the
#' variance when the frame order acts as an implicit stratification.
#'
#' The generalized types read as random only the hits beyond the whole
#' part of each unit's expected hits, so a stratum whose expected hits are
#' all whole numbers adds no variance at its stage. `minimum_replacement =
#' "brewer"` adds a finite population correction to these hits, for a
#' frame order unrelated to the outcome, and understates the variance when
#' neighbors in the order differ more than units drawn at random. With
#' `minimum_replacement = "syg"`, the Sen-Yates-Grundy form with the exact
#' joint probabilities of `pps_chromy` is design-unbiased and varies more
#' from sample to sample.
#'
#' The joint expected hits of `pps_systematic_mr` can be zero for a pair, and
#' then no design-unbiased variance estimator exists from one sample, so the
#' reading with replacement applies, with the order caveat of the systematic
#' stages. The estimator of a total is design-unbiased under both methods.
#' `survey::ppsmat()` does not apply, because the diagonal of their joint matrix
#' contains `E(K_i^2)`, not `E(K_i)`. Where independent samples can be drawn,
#' `execute(reps = R)` with `type = "random_groups"` repeats the selection,
#' random start included.
#'
#' # Balanced, spatial and custom methods
#'
#' `cube` without bounds is linearized with the high-entropy approximation,
#' which ignores the balancing. Balancing removes the part of the variance that
#' the outcome shares with the balancing variables, so this variance is too
#' large, the more so as the outcome follows them. With `variance_options =
#' list(balanced = "deville_tille")`, the generalized types estimate the
#' variance of a total calibrated on the balancing totals (Deville and
#' \enc{Tillé}{Tille} 2005). This form assumes that the balancing equations hold
#' exactly, so for a total that is not calibrated it understates the variance,
#' the more so as the outcome follows the balancing variables (Breidt and
#' Chauvet 2011). `balanced = "landing"` adds the variance of the landing phase
#' for the part of the outcome that the balancing variables fit, from redraws of
#' the design on the frame. This combination is samplyr's own and has no
#' published study. It can still understate in a small sample, and for an
#' outcome far from linear in the balancing variables.
#'
#' `cube` with `bound()`, `lpm2` and `scps` have no linearization and no joint
#' matrix. The generalized types use the local mean form on the `spread` columns
#' for `lpm2` and `scps` (\enc{Grafström}{Grafstrom} and Schelin 2014), and the
#' forms of a `cube` stage for a bounded cube, with the bound categories among
#' the balancing variables under `"deville_tille"`. The local mean form has no
#' factor 1 - pi, so it overstates the variance of an outcome with no spatial
#' structure. `type = "subbootstrap"`, and `"mrbbootstrap"` when no size is
#' given, give a generic bootstrap, which does not reproduce the constraints or
#' the spatial algorithm.
#'
#' `cube_wr` fixes the integer part of each unit's expected hits, and only
#' the hits beyond it vary. Linearization and the generic replicates read
#' every hit as drawn with replacement, which overstates the variance when
#' units exceed one expected hit. The generalized types read only the
#' extra hits as random, as drawn with replacement by default, or through
#' their residuals on the balancing variables with `"deville_tille"`. Both
#' forms treat the extra hits as independent draws, which they are not,
#' and the direction of that error is not known.
#'
#' A method registered with `sondage::register_method()` is exported as
#' the built-in methods of its declared `variance_family`: `"srs"`,
#' `"pps_brewer"`, `"poisson"` and `"wr"` as their names state,
#' `"systematic"` as `pps_systematic`, `"balanced"` as `cube`, `"spatial"`
#' as `lpm2` and `"pmr"` as `pps_chromy`. `"unsupported"` has no
#' linearization. samplyr checks that the family name is known, and the
#' author of the method is responsible for choosing the family that
#' matches it. A method drawn with both `aux` and `spread` has no derived
#' variance, and a random-size method with no declared family has none,
#' because its selections are not known to be independent. For these,
#' `type = "subbootstrap"` gives a generic bootstrap.
#'
#' # Two-phase samples and occasions
#'
#' The section "Two-phase samples" of [as_svydesign()] gives the samples that
#' it exports as two phases. For another two-phase sample, an
#' ultimate-cluster design that reads the phase-1 units as drawn with
#' replacement overstates the variance, the more so as the phase-1
#' sampling fraction is large. The section "Samples that can be
#' replicated" of [as_svrepdesign()] gives the two-phase samples accepted
#' by each replicate type.
#'
#' `method = "full"`, the default, computes the phase-1 part of the
#' variance stage by stage, with the finite population corrections of
#' phase 1. `"approx"` and `"simple"` compute it from the phase-2 rows.
#' When phase 2 subsamples inside the units selected by phase 1, that part
#' is overstated, with a warning. `"full"` requires the
#' probabilities of every stage of phase 1, so it stops with an error for
#' a phase 1 drawn with replacement above a later stage, and when phase 2
#' subsamples inside clusters drawn with replacement at the last stage of
#' phase 1. In the second case, draw the units of those clusters as a
#' stage of phase 1 first, with `add_stage() |> draw(frac = 1)`.
#'
#' A single-stage phase 2 drawn by `pps_sampford`, `pps_cps`, `pps_brewer`,
#' `pps_sps` or `pps_pareto` is exported with its joint probabilities
#' under `method = "full"`, in the Sen-Yates-Grundy form for the phase-2
#' term. The phase-1 term has the Horvitz-Thompson form of `survey`, so the
#' variance can be negative on some samples. A systematic PPS phase 2,
#' a multi-stage phase 2 with an unequal-probability stage, `"approx"` or
#' `"simple"` with such a phase 2, and any other unequal-probability,
#' balanced or spatial phase 2 stop the export with an error.
#'
#' A phase 2 drawn across the phase-1 units by class keeps the sample size of
#' the plan. Its linearized variance of a total is unbiased, but on one sample
#' it can be unstable and negative, the more so as the mean of the outcome is
#' large compared with its spread, and [as_svydesign()] warns. A mean, a ratio
#' or a proportion is linearized on residuals, so estimate a total as the known
#' population size times the mean. A phase 2 drawn inside each phase-1 unit,
#' with `stratify_by()` on the unit, does not have this instability. A phase-2
#' stratum with one sampled unit has no pair to compare, and [as_svydesign()]
#' warns, so draw at least two units in each.
#'
#' A second phase of the kind described in the section "A subsample within pools
#' is one phase" of [as_svydesign()] is exported as phase 1's multi-stage design
#' with the smaller final sample size. This is its exact design, so the
#' linearized variance includes the corrections of phase 1.
#'
#' An occasion is a second phase of its master, and [panel_assignment]
#' gives its exports. A
#' one-stage master that selected every unit has no first-phase variance.
#' The export stratifies its occasion by quota block, with the size of
#' each block as the finite population correction, which gives the
#' variance of the activation.
#'
#' # Generalized replicates
#'
#' The types `"gen_boot"` and `"fay_gen_rep"` of [as_svrepdesign()] start
#' from a variance estimator of the total that is a quadratic form in the
#' weighted values of the sample's rows. The estimator has one term per
#' stage, computed on the totals of the stage's units within each stratum
#' of each parent unit. The book appendix "Notation and formulas" gives the
#' equation of each term.
#'
#' ## Stage terms
#'
#' - `srswor`, `systematic`: the SRS estimator with its finite population
#'   correction.
#' - `srswr`, `pps_multinomial`: the with-replacement estimator, over the
#'   draws, so a unit drawn twice counts twice.
#' - `bernoulli`, `pps_poisson`: the Poisson estimator.
#' - `pps_cps`, `pps_sampford`: the Sen-Yates-Grundy form with the exact
#'   joint probabilities.
#' - `pps_brewer`, `pps_sps`, `pps_pareto`, `pps_systematic`, `cube`:
#'   Brewer's approximation.
#' - `systematic = "sd1"` or `"sd2"`: the successive differences of SD1 or
#'   SD2, over the units in the order of the sampler, recorded on the
#'   sample.
#' - `cube` with `balanced = "deville_tille"`: the residuals of the totals
#'   on the balancing variables (Deville and \enc{Tillé}{Tille} 2005). With
#'   `balanced = "landing"`, the same plus the variance of the balancing
#'   totals over redraws of the design on the frame.
#' - `lpm2`, `scps`: the local mean form over each unit and its nearest
#'   sampled neighbors on the `spread` columns.
#' - `pps_chromy`, `pps_systematic_mr`: the with-replacement estimator over
#'   the units with an extra hit, each with the mean of the totals of its
#'   hits, so the hits of the integer part add no variance. `minimum_replacement =
#'   "brewer"` adds the factor `1 - f_k` of each unit's fractional part, and
#'   `"syg"` uses the Sen-Yates-Grundy form on the extra hits of
#'   `pps_chromy`.
#' - `cube_wr`: the with-replacement estimator over the extra hits, each
#'   read as one draw, so the hits of the integer part add no variance. With
#'   `balanced = "deville_tille"`, the residuals of the same hits on the
#'   balancing variables.
#'
#' The Sen-Yates-Grundy terms require the exact joint probabilities of the
#' stage, so the sample's record must give every unit's first-order value.
#' This form is used for a `pps_brewer` stratum with two draws left after its
#' certainty units, or small enough to enumerate, when the record gives these
#' values, and Brewer's approximation otherwise. The `pps_brewer` entry of `variance_options` fixes the form
#' either way. A minimum-replacement stratum where only one unit has an
#' extra hit has no other unit to compare it with, so every hit of the
#' stratum is read as drawn with replacement, and a request for the exact
#' form stops the export with an error there. A stratum with one sampled
#' unit outside certainty stops the export with an error. A registered
#' method is treated as its declared `variance_family` states.
#'
#' ## Combining the stages
#'
#' The term of a stage below the first is multiplied by the product of the
#' probabilities of its parent unit at the stages above (\enc{Särndal}{Sarndal},
#' Swensson and Wretman 1992, Result 4.3.1). A unit selected with certainty has
#' no term, and the multiplier of the stage below it is one. Below a stage drawn
#' with replacement, the multiplier is zero, because the term of that stage
#' contains the stages below it. Under minimum replacement, each hit has its own
#' multiplier, which depends on whether the unit has an extra hit. A selected
#' unit with no lower-stage units remains in its stratum with a total of zero.
#' With `tau = "auto"`, no replicate weight is negative (Beaumont and Patak
#' 2012). `max_rank` bounds the number of columns of the factor matrix, which
#' for SD2 exceeds the rank of the form by one per stratum.
#'
#' ## Two-phase designs
#'
#' A second phase of the kind described in the section "A subsample within
#' pools is one phase" of [as_svydesign()] is exported as one phase.
#' Another second phase of one stage, drawn from the phase-1 rows by
#' SRSWOR, Bernoulli, Poisson PPS or a PPS method with joint probabilities,
#' has the two-phase form of \enc{Särndal}{Sarndal}, Swensson and Wretman
#' (1992, sec. 9.3). For a second phase of fixed size, the first-phase term
#' is written on pairs of units by default (`twophase = "syg"`,
#' Hidiroglou, Rao and Haziza 2009), which is positive semidefinite
#' whenever the pair weights are nonnegative. A stage-1 term over clusters,
#' under a second phase of elements inside them, has a generalized pair
#' form, which can be indefinite and is then projected unless
#' `psd = "no_projection"`, so [variance_estimators()] reports it as
#' approximate.
#'
#' A second phase drawn in several stages by SRSWOR, with strata at its
#' first stage only and rows at its last, adds its own multi-stage form on
#' the phase-1 rows. An `lpm2`, `scps` or `cube` second phase, or a method
#' registered with the `"spatial"` or `"balanced"` family, adds the form of
#' its method on the phase-1 rows and reads its pairs as drawn
#' independently, so it is as approximate as that form. An occasion has
#' the two-phase form with its master as the first phase and the
#' activation, SRSWOR within quota blocks, as the second. Any other second
#' phase of several stages, a second-phase unit that cuts across the units
#' of a first-phase stage, a first phase with a `pps_chromy`,
#' `pps_systematic_mr` or `cube_wr` stage, three phases or more, a window of several
#' occasions, a bounded `cube` second phase and finalized reserves stop
#' the export with an error. Shared weights replicate their source,
#' including a two-phase source.
#'
#' With a `seed` in `variance_options`, the `"gen_boot"` factors of a
#' two-phase sample with a Bernoulli, Poisson or SRSWOR second phase are
#' the factors of its first-phase rows plus an independent part for the
#' second phase, whose covariance is the two-phase form less the mapped
#' first-phase form. This difference is positive semidefinite for a second
#' phase stratified as the first phase, or not stratified. It can be
#' indefinite when the second-phase strata cut across the first-phase
#' strata, and for a first phase drawn by Poisson sampling or with unequal
#' probabilities. Under `psd = "projection"`, an indefinite second-phase
#' part is projected and the replicates remain matched. Under
#' `"no_projection"`, the replicates are not matched with the first phase
#' and have the variance of the original form, and an indefinite total
#' form stops the export. With `exact_vcov = TRUE`, the construction
#' requires more replicates than the ranks of the two phases together, and
#' the form must stay within `max_block`. The section "Matched replicates
#' of two phases" of [as_svrepdesign()] gives the use of these replicates.
#'
#' @references
#' Ash, S. (2014). Using successive difference replication for estimating
#' variances. *Survey Methodology*, 40(1), 47-59.
#'
#' Beaumont, J.-F. and Patak, Z. (2012). On the generalized bootstrap for
#' sample surveys with special attention to Poisson sampling.
#' *International Statistical Review*, 80(1), 127-148.
#'
#' Berger, Y. G. (2004). A simple variance estimator for unequal probability
#' sampling without replacement. *Journal of Applied Statistics*, 31(3),
#' 305-315.
#'
#' Breidt, F. J. and Chauvet, G. (2011). Improved variance estimation for
#' balanced samples drawn via the cube method. *Journal of Statistical
#' Planning and Inference*, 141(1), 479-487.
#' \doi{10.1016/j.jspi.2010.06.022}
#'
#' Brewer, K. R. W. and Donadio, M. E. (2003). The high entropy variance of the
#' Horvitz-Thompson estimator. *Survey Methodology*, 29(2), 189-196.
#'
#' Chromy, J. R. (2009). Some generalizations of the Horvitz-Thompson
#' estimator. *Proceedings of the Survey Research Methods Section, American
#' Statistical Association*, 217-227.
#'
#' Cochran, W. G. (1977). *Sampling Techniques*. 3rd edition. Wiley.
#'
#' Deville, J.-C. and \enc{Tillé}{Tille}, Y. (2005). Variance approximation
#' under balanced sampling. *Journal of Statistical Planning and
#' Inference*, 128(2), 569-591.
#'
#' \enc{Grafström}{Grafstrom}, A. and Schelin, L. (2014). How to select
#' representative samples. *Scandinavian Journal of Statistics*, 41(2),
#' 277-290.
#'
#' Hansen, M. H. and Hurwitz, W. N. (1943). On the theory of sampling from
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
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992). *Model Assisted
#' Survey Sampling*. Springer.
#'
#' Valliant, R., Dever, J. A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*, 2nd ed. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*, 2nd ed.
#' Springer.
#'
#' @seealso [as_svydesign()], [as_svrepdesign()], [joint_expectation()],
#'   [selection_methods]
#'
#' In the book *Survey Sampling Design with R*:
#' - [Weights, sampling errors and the hand-off](https://www.stats4d.com/sampling-design-r-book/chapters/13-weights-errors.html),
#'   for successive differences and minimum replacement.
#' - [Rotating panels and master samples](https://www.stats4d.com/sampling-design-r-book/chapters/20-panels-master-samples.html),
#'   for the variance of an occasion.
#' - [Two-phase designs and subsamples](https://www.stats4d.com/sampling-design-r-book/chapters/22-two-phase.html).
#' - [Notation and formulas](https://www.stats4d.com/sampling-design-r-book/chapters/appendix-a-formulas.html),
#'   for the stage formulas and the replicate factors.
#' - [Selection methods](https://www.stats4d.com/sampling-design-r-book/chapters/appendix-c-methods.html).
#' - [Custom selection methods](https://www.stats4d.com/sampling-design-r-book/chapters/appendix-d-custom-methods.html),
#'   for the registered variance families.
#'
#' @family reference topics
#' @name variance_estimation
NULL
