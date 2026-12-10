#' Selection methods
#'
#' The eighteen selection methods samplyr ships, what each one requires, and
#' how registered methods extend the set. [draw()] chooses among them with
#' its `method` argument.
#'
#' Eighteen methods are built in, in three families: equal probability, PPS
#' (probability proportional to size, all requiring `mos`), and balanced.
#'
#' | Method              | Replacement | Size   | `mos`    | Also takes      |
#' |---------------------|-------------|--------|----------|-----------------|
#' | `srswor`            | Without     | Fixed  | -        | `prn`           |
#' | `srswr`             | With        | Fixed  | -        | -               |
#' | `systematic`        | Without     | Fixed  | -        | -               |
#' | `bernoulli`         | Without     | Random | -        | `prn`           |
#' | `pps_systematic`    | Without     | Fixed  | Required | -               |
#' | `pps_brewer`        | Without     | Fixed  | Required | -               |
#' | `pps_cps`           | Without     | Fixed  | Required | -               |
#' | `pps_sampford`      | Without     | Fixed  | Required | -               |
#' | `pps_poisson`       | Without     | Random | Required | `prn`           |
#' | `pps_sps`           | Without     | Fixed  | Required | `prn`           |
#' | `pps_pareto`        | Without     | Fixed  | Required | `prn`           |
#' | `pps_multinomial`   | With        | Fixed  | Required | -               |
#' | `pps_chromy`        | Minimum     | Fixed  | Required | -               |
#' | `pps_systematic_mr` | Minimum     | Fixed  | Required | -               |
#' | `cube`              | Without     | Fixed  | Optional | `aux`           |
#' | `cube_wr`           | With        | Fixed  | Optional | `aux`           |
#' | `lpm2`              | Without     | Fixed  | Optional | `spread`        |
#' | `scps`              | Without     | Fixed  | Optional | `spread`, `prn` |
#'
#' Every method takes either `n` or `frac`, except `pps_cps`, which requires
#' `n`. For fixed-size methods, `frac` follows the `round` parameter (ceiling
#' by default). Bernoulli and PPS Poisson use an unrounded expected target.
#' `prn` in the last column marks the methods that accept permanent random
#' numbers for coordination, and it is always optional. `cube` takes `aux`
#' optionally, whereas `lpm2` and `scps` require `spread`.
#'
#' # What each method does
#'
#' - `srswor`, the default, is simple random sampling.
#' - `srswr` allows a unit to be drawn more than once.
#' - `systematic` selects at a fixed interval.
#' - `bernoulli` makes an independent trial for each unit.
#' - `pps_systematic` is order-sensitive, with exact first-order
#'   probabilities. Sorted with `control`, it spreads the sample over the
#'   sorted variables.
#' - `pps_brewer` is Brewer's general method for any `n`, with exact
#'   first-order probabilities, and joint probabilities that are exact for
#'   two draws per stratum or in a stratum small enough to enumerate, and
#'   approximate beyond. `PPS_BREWER` in SAS
#'   and SPSS selects two units per stratum.
#' - `pps_cps` has the highest entropy and exact joint probabilities.
#' - `pps_sampford` has exact Sampford joint probabilities. It is the
#'   `PPS_SAMPFORD` method of SAS and SPSS.
#' - `pps_poisson` is the PPS analog of Bernoulli sampling.
#' - `pps_sps` (sequential Poisson) and `pps_pareto` meet their probability
#'   targets only approximately.
#' - `pps_multinomial` allows any number of hits, with the Hansen-Hurwitz
#'   estimator.
#' - `pps_chromy` is sequential and order-sensitive, the method of SAS
#'   `PPS_SEQ`.
#' - `pps_systematic_mr` is systematic PPS without the cap at 1, the method
#'   of SAS `PPS_SYS`. `pps_systematic` caps each chance at 1 and takes a
#'   large unit once, whereas `pps_systematic_mr` hits it once per sampling
#'   interval its size spans.
#' - `cube` is the cube method of Deville and \enc{Tillé}{Tille} (2004),
#'   which balances the sample on `aux` so that Horvitz-Thompson estimates
#'   of auxiliary totals match or nearly match population totals, with
#'   equal or unequal (`mos`) inclusion probabilities. Stratified, it uses
#'   the stratified cube algorithm (Chauvet 2009). `"balanced"` is a
#'   compatibility alias for it, and at most two stages of a design may use
#'   a balanced-family method.
#' - `cube_wr` is the cube method with replacement of Rubin and Chauvet
#'   (2026), for a sample balanced on `aux` whose units can be hit several
#'   times. A unit takes the whole part of its expected hits for sure, and
#'   the hits beyond it are balanced. It can take more than one hit beyond
#'   the whole part, so the draw is not of minimum replacement. Strata are
#'   drawn apart. The stages below it must take every unit
#'   (`draw(frac = 1)`), and `spread`, `prn`, count bounds and certainty
#'   rules are not taken.
#' - `lpm2` and `scps` spread the sample in space.
#'
#' `Minimum` in the Replacement column is probability minimum replacement.
#' `pps_chromy` and `pps_systematic_mr` draw a unit either
#' \eqn{\lfloor E \rfloor}{floor(E)} or \eqn{\lceil E \rceil}{ceiling(E)}
#' times, where \eqn{E} is its expected number of hits, so a unit is never hit
#' more often than its size warrants. When every \eqn{E} is below 1,
#' `pps_systematic_mr` draws the units `pps_systematic` draws from the same
#' seed.
#'
#' # Choosing a PPS method
#'
#' When a protocol names the method, use that method.
#'
#' Otherwise a general fixed-size method is the usual choice. `pps_brewer`,
#' `pps_cps` and `pps_sampford` select any number of units, ignore the frame
#' order and give every pair of units a positive joint probability, so the
#' variance can be estimated from the design. The joint probabilities are
#' exact for CPS and Sampford, and for Brewer with two draws per stratum or
#' in a stratum small enough to enumerate, and approximate for Brewer
#' beyond.
#'
#' `pps_systematic`, `pps_systematic_mr` and `pps_chromy` depend on the
#' frame order. Sorted with `control`, they spread the sample over the
#' sorted variables, which is why many household survey protocols use them.
#' Both systematic methods can give some pairs of units a joint probability
#' of zero, which rules out a design-unbiased variance estimator, and a
#' frame whose order resonates with the sampling interval can make their
#' standard errors far too small. [as_svydesign()] uses Brewer's
#' approximation for a `pps_systematic` stage, treats a `pps_systematic_mr`
#' stage as drawn with replacement, and warns for both. A `pps_chromy`
#' stage is treated as drawn with replacement too ([variance_estimation]).
#'
#' `pps_poisson`, `pps_sps` and `pps_pareto` take permanent random numbers,
#' for samples coordinated across occasions or surveys.
#'
#' # Spreading the sample
#'
#' A protocol that sorts the frame by geography wants the sample spread over
#' the areas it sorts by. samplyr reaches that spread in four ways, and each
#' pays for it differently.
#'
#' - `control` with `pps_systematic`, `pps_systematic_mr` or `pps_chromy`
#'   gives implicit stratification, with the variance limits given above.
#' - Finer strata in [stratify_by()], down to two units per stratum, with a
#'   general method. Every joint probability stays positive, at the cost of
#'   more strata and smaller takes in each.
#' - `method = "cube"` with `aux = c(bound(province))` fixes the count in
#'   each province to an integer adjacent to its expected count.
#' - `method = "lpm2"` or `"scps"` with `spread` spreads the sample in space.
#'
#' The last two keep exact first-order probabilities, but their joint
#' probabilities and linearization are refused. Their variance comes from the
#' generalized replicates, the generic `subbootstrap`, or `mrbbootstrap` when
#' no size is given ([variance_estimation]). No method dominates the others,
#' and the choice depends on the variance the analysis needs.
#'
#' # Selection and inference
#'
#' Every method above draws a sample when its inputs are met, but selection
#' support and variance support are separate contracts. [variance_estimation]
#' gives how each method's variance is estimated and how exact it is.
#'
#' SPS, Pareto and custom approximate targets require
#' `allow_approximate = TRUE` in [exante_expectation()] and
#' [exante_overlaps()]. Estimates using these targets need not be
#' design-unbiased. Unknown probabilities are refused. Probability and
#' variance declarations by a custom-method author are contracts, not proofs.
#'
#' The two order-sampling methods part ways in small pools. Their realized
#' inclusion probabilities depart from the targets as the take shrinks,
#' and those of `pps_pareto` stay closer to them than those of `pps_sps`,
#' so an estimator built on the targets is less biased. For coordinated
#' samples from small pools, prefer `pps_pareto`.
#'
#' # Fixed vs random sample size
#'
#' Where the table says **Fixed**, `n` is the realized sample size. Where it
#' says **Random**, `n` is the *expected* size. It is converted to
#' `frac = n / N` (with `N` the stratum or frame size) and the realized count
#' varies around it.
#'
#' For `pps_poisson`, the raw inclusion probabilities are computed as
#' \eqn{\pi_i = f \cdot x_i / \bar{x}}{pi_i = f * x_i / mean(x)} where
#' \eqn{f} is `frac` and \eqn{x_i} is the MOS value. Any \eqn{\pi_i > 1}
#' is clipped to 1, so the expected sample size
#' \eqn{E[n] = \sum \min(\pi_i, 1)}{E[n] = sum(min(pi_i, 1))} can be less
#' than \eqn{f \cdot N}{f * N} when large units dominate the MOS
#' distribution. Use `certainty_size` or `certainty_prop` to handle these
#' dominant units explicitly. The excess is not given to other units, so
#' `frac = 1` takes every unit only when the MOS is constant, as `n = N`
#' does. `draw(frac = 1, method = "srswor")` without `mos` takes every
#' unit.
#'
#' Declaring certainty units does more than remove them. The remainder is
#' re-resolved over the reduced target and the reduced MOS total, so the
#' surviving chances can rise. The remaining expected take equals the reduced
#' target only if no remaining probability needs clipping. See [draw()] for the
#' certainty-adjusted `n` and `frac` contract.
#'
#' This is not silent. `execute()` warns with class
#' `samplyr_warning_poisson_shortfall` once per stage when a pool's resolved
#' expectation falls more than 5% below what that pool could reach, naming the
#' pools affected and how many chances were clipped. The comparison is against
#' the reachable target rather than the request, since a pool asked for more
#' units than it holds has already had its target reduced by the population,
#' which `samplyr_warning_nominal_cap` reports, and only the further
#' reduction that saturation caused is charged here. A design reduced both
#' ways gets both warnings.
#'
#' The shortfall is a gap between the nominal and realized design, not a bias.
#' Horvitz-Thompson estimates from a saturated Poisson design remain unbiased,
#' because the weights are the reciprocals of the resolved probabilities.
#'
#' When an allocation method is set in [stratify_by()] (`equal`, `proportional`,
#' `neyman`, `optimal`, `power`), specify total sample size via `n`. Combining
#' `alloc` with `frac` is not supported.
#'
#' # Registered methods
#'
#' A method registered with [sondage::register_method()] is named
#' `"pps_<name>"` for `type = "wor"` or `type = "wr"`, and
#' `"balanced_<name>"` for `type = "balanced_wor"`, where `mos` is
#' optional. sondage still treats `type = "balanced"` as that type.
#' `supports_aux = TRUE` permits ordinary balancing variables in `aux`, and
#' `supports_spread = TRUE` requires coordinates in `spread`. To draw such
#' a function without coordinates, register it again under another name,
#' without `supports_spread = TRUE`. A method
#' declaring both takes `aux` and `spread` together, for a sample that is
#' balanced and well spread. Under [stratify_by()], a method declaring
#' `supports_strata = TRUE` draws all strata in one call, as `"cube"` does,
#' and any other registered method draws each stratum on its own.
#'
#' Its weights are `1 / pik`, the inclusion expectation (target inclusion
#' probabilities, or expected hits for `type = "wr"`) samplyr hands to the
#' method. A selected unit whose `pik` is zero has no weight, and execution
#' refuses it (`samplyr_error_zero_chance_selected`). The `probabilities` tier
#' declared at registration is `"exact"` (the design's first-order inclusion
#' probabilities, or expected hits, equal `pik`), `"approximate"` (to a
#' documented approximation, as in Pareto sampling), or `"unknown"`, the
#' default. [draw()] refuses `"unknown"`, because `pik` is then a selection
#' weight only and the weights would be systematically biased. The classic trap
#' is `sample(prob = pik)`. With `replace = TRUE` its expected hits equal `pik`,
#' a valid `type = "wr"` method, but its inclusion probabilities without
#' replacement do not, so a `type = "wor"` wrapper's tier is unknown.
#'
#'
#' @references
#' `srswor`, `srswr`, `systematic`, `bernoulli`, `pps_systematic`,
#' `pps_multinomial`:
#' Cochran, W. G. (1977). *Sampling Techniques*, 3rd ed. Wiley.
#'
#' `pps_brewer`:
#' Brewer, K. R. W. (1975). A simple procedure for sampling
#' \eqn{\pi}{pi}pswor. *Australian Journal of Statistics*, 17(3), 166-172.
#'
#' `pps_cps`: \enc{Hájek}{Hajek}, J. (1964). Asymptotic theory of rejective
#' sampling with varying probabilities from a finite population. *Annals of
#' Mathematical Statistics*, 35(4), 1491-1523.
#'
#' Chen, X.-H., Dempster, A. P. and Liu, J. S. (1994). Weighted finite
#' population sampling to maximize entropy. *Biometrika*, 81(3), 457-469.
#'
#' `pps_sampford`:
#' Sampford, M. R. (1967). On sampling without replacement with unequal
#' probabilities of selection. *Biometrika*, 54(3/4), 499-513.
#'
#' `pps_poisson`:
#' \enc{Tillé}{Tille}, Y. (2006). *Sampling Algorithms*. Springer.
#'
#' `pps_sps`:
#' Ohlsson, E. (1998). Sequential Poisson sampling.
#' *Journal of Official Statistics*, 14(2), 149-162.
#'
#' `pps_pareto`:
#' \enc{Rosén}{Rosen}, B. (1997). Asymptotic theory for order sampling.
#' *Journal of Statistical Planning and Inference*, 62(2), 135-158.
#'
#' `pps_multinomial`, `srswr`:
#' Hansen, M. H. and Hurwitz, W. N. (1943). On the theory of sampling from
#' finite populations. *Annals of Mathematical Statistics*, 14(4), 333-362.
#' \doi{10.1214/aoms/1177731356}
#'
#' `pps_chromy`:
#' Chromy, J. R. (1979). Sequential sample selection methods.
#' *Proceedings of the Survey Research Methods Section, ASA*, 401-406.
#'
#' `pps_systematic`, `pps_systematic_mr`:
#' Madow, W. G. (1949). On the theory of systematic sampling, II.
#' *Annals of Mathematical Statistics*, 20(3), 333-354.
#' \doi{10.1214/aoms/1177729988}
#'
#' `cube`, `balanced`:
#' Deville, J.-C. and \enc{Tillé}{Tille}, Y. (2004). Efficient balanced
#' sampling: the cube method. *Biometrika*, 91(4), 893-912.
#'
#' Chauvet, G. (2009). Stratified balanced sampling.
#' *Survey Methodology*, 35(1), 115-119.
#'
#' `cube_wr`:
#' Rubin, J. and Chauvet, G. (2026). With-replacement balanced sampling.
#' *Scandinavian Journal of Statistics*, 53(4), 1461-1470.
#' \doi{10.1111/sjos.70091}
#'
#' `lpm2`:
#' \enc{Grafström}{Grafstrom}, A., \enc{Lundström}{Lundstrom}, N. L. P. and
#' Schelin, L. (2012). Spatially balanced sampling through the pivotal method.
#' *Biometrics*, 68(2), 514-520. \doi{10.1111/j.1541-0420.2011.01699.x}
#'
#' `scps`:
#' \enc{Grafström}{Grafstrom}, A. (2012). Spatially correlated Poisson
#' sampling. *Journal of Statistical Planning and Inference*, 142(1),
#' 139-147. \doi{10.1016/j.jspi.2011.07.003}
#'
#' \enc{Grafström}{Grafstrom}, A. and Matei, A. (2018). Coordination of
#' spatially balanced samples. *Survey Methodology*, 44(2), 215-238.
#'
#' Matei, A., Smith, P. A., Smeets, M. J. E. and Klingwort, J. (2023).
#' Targetted double control of burden in multiple surveys. *Survey
#' Methodology*, 49(2), 363-384.
#'
#'
#' @name selection_methods
#' @family reference topics
#' @seealso [draw()] to set a method on a stage,
#'   [variance_estimation] for how each method's variance is estimated,
#'   [joint_expectation()] for which methods yield exact second-order
#'   quantities
NULL

#' Specify how units are selected
#'
#' @description
#' `draw()` sets the sample size or sampling fraction, the selection method,
#' and whatever that method needs: a measure of size for PPS, auxiliary
#' variables for balanced sampling, coordinates for spatial spread. Every
#' stage in a sampling design ends with `draw()`, which closes it. A second
#' `draw()`, or a [stratify_by()] or [cluster_by()] after it, is refused, and
#' [sampling_design()] describes the stage grammar.
#'
#' What a scalar `n` counts depends on the stage:
#'
#' | Stage | `n = 5` takes |
#' |---|---|
#' | No [stratify_by()] | 5 units |
#' | `stratify_by()` without `alloc` | 5 units in each stratum |
#' | `stratify_by(alloc = )` | 5 units in all, shared across the strata |
#' | A later stage | The same, within each selected parent unit |
#'
#' @param .data A `sampling_design` object (piped from [sampling_design()],
#'   [add_stage()], [stratify_by()], or [cluster_by()]).
#' @param n Sample size. Can be:
#'   - A scalar: the size taken in each stratum when [stratify_by()] has no
#'     `alloc`, or the total shared across the strata when it has one. At a
#'     later stage either meaning applies within each selected parent, so a
#'     total is a total per parent, not one for the whole survey.
#'   - A named vector: stratum-specific sizes (for single stratification
#'     variable). A numeric stratum is named by its number as
#'     `as.character()` writes it, as svyplan names its
#'     sizes, and the same holds for a character column of a data frame.
#'     A name, or a data frame row, for a stratum the stage cannot
#'     reach is refused at execution.
#'     A named vector or a data frame gives the sizes itself, so it is
#'     refused alongside `alloc`.
#'     `Inf` takes every unit of a stratum in the frame the stage runs on, so
#'     a take-all stratum stays whole when the design is executed on a later
#'     register where it has grown: `draw(n = c(small = 20, large = Inf))`.
#'     Each of its units has chance one and stage weight one. The measure of
#'     size does not set any chance there, so a unit of size zero or with a
#'     missing size is taken too.
#'     It is refused for a stage as a whole and for a method that can
#'     select a unit more than once. To take every unit of a stage, use
#'     `draw(frac = 1, method = "srswor")` without `mos`.
#'   - A data frame: stratum-specific sizes, with every stratification column
#'     of [stratify_by()] and an `n` column. For a take per parent unit,
#'     stratify the stage by the parent's cluster id:
#'     `add_stage() |> stratify_by(ea_id) |> draw(n = take)`. The table may
#'     cover every parent of the design, and a continuation on a listing of
#'     the selected parents uses only their rows. Entries for parents the
#'     sample did not select are not checked, so a mistyped identifier that
#'     matches no selected parent passes unnoticed.
#'   - A svyplan size or plan object, a certainty-aware
#'     [svyplan::n_alloc_joint()] plan with a `psu` register included. Each
#'     stage takes its own size from the plan, as the section "Sizes from
#'     svyplan" describes, and a precision assessment or an
#'     [svyplan::n_panel()] plan is refused.
#'
#'   Fixed-size methods and allocation methods need whole units. For
#'   random-size methods (`bernoulli`, `pps_poisson`, or a custom method
#'   registered with `fixed_size = FALSE`), `n` is the **expected** sample
#'   size, converted to `frac = n / N`, and may be fractional (`n = 2.6`)
#'   when no allocation method is given. At a later stage it is the expected
#'   take in each parent unit, whatever the parent's size.
#'   [selection_methods] explains the fixed versus random distinction and the
#'   warning raised when `pps_poisson` falls short of `n`.
#' @param frac Sampling fraction: a scalar for all strata, a named vector of
#'   stratum-specific fractions, or a data frame with every stratification
#'   column and a `frac` column. Give `n` or `frac`, not both.
#' @param ... These dots are for future extensions and must be empty.
#'   Arguments after `...` must be named in full, so a positional fourth
#'   argument is refused rather than taken for `min_n`.
#' @param min_n Minimum sample size per stratum, `NULL` (no minimum) by
#'   default. With `frac`, a stratum whose rounded `N_h * frac` falls short
#'   is raised to `min_n`. With an allocation method, a stratum assigned
#'   fewer units is raised to `min_n` and the other strata give up the
#'   difference. For without-replacement designs a `min_n` above a
#'   stratum's population makes that stratum a census. `min_n` counts the
#'   stratum's whole take, certainty units included, so a stratum can hold
#'   fewer than `min_n` units drawn outside certainty, and `execute()` names
#'   one left with a single such unit (`samplyr_message_singleton_pool`).
#'   Allocations that give a nonempty stratum zero units are refused.
#'   `min_n = 1` requests positive allocations explicitly. For minimums that
#'   differ by stratum, compute the sizes and pass them as a named `n` or a
#'   data frame.
#' @param max_n Maximum sample size per stratum, `NULL` (no maximum) by
#'   default. With `frac`, a stratum's rounded take is capped at `max_n`.
#'   With an allocation method, a stratum assigned more is capped and the
#'   surplus goes to the other strata.
#'
#'   With `frac`, the bounds follow SPSS CSPLAN (`RATE` with `MINSIZE` and
#'   `MAXSIZE`) and SAS SURVEYSELECT (`SAMPRATE=` with `NMIN=` and `NMAX=`).
#'   Each stratum, or each parent unit at a later stage, is bounded on its
#'   own after `round`, with no fixed total. A random-size method bounds its
#'   expected size. With `n` and no allocation method, the bounds are
#'   ignored with a warning.
#'
#'   Under an allocation method the bounds narrow a range the stratum
#'   population already caps. The
#'   "Population bounds and redistribution" section of [stratify_by()] gives
#'   how the surplus is shared and why with-replacement methods differ.
#'   `frame_summary(design, frame, detail = "pool")` reports the per-stratum
#'   target each bound produces, without selecting or consuming random
#'   numbers.
#' @param reserve Number of reserve units listed after the main take of
#'   each pool, `NULL` (no reserve) by default, a whole number of at least 1, or
#'   `Inf` to list every unit of the pool. Each pool lists its take plus
#'   `reserve` units in a random order, the take first and the reserve in
#'   release order. `n` and `frac` keep their meaning, the take to be
#'   interviewed, and a pool too small for the whole list lists what it has. A
#'   svyplan plan given as `n` with a rate below 1 for the units the reserve
#'   replaces warns (`samplyr_warning_reserve_plan_rates`), since its take can
#'   already make up for them. A reserve needs `method = "srswor"` or
#'   `"systematic"` and a take of at least 2 in every pool, which [execute()]
#'   and [validate_frame()] check for a take given by `frac`, an allocation or a
#'   plan, before anything is drawn. One stage of a design can carry a reserve,
#'   and panels cannot be assigned at that stage.
#'
#'   The executed sample holds the whole list, ranked in `.reserve_k`, and
#'   is exported only once [execute()] settles it. [reserve_lists] describes
#'   the field protocol, the list's weights, the settlement and how to size
#'   the reserve.
#' @param method Selection method, `"srswor"` by default.
#'   [selection_methods] lists the eighteen built-ins with what each one
#'   requires and the paper behind each.
#'
#'   A method registered with [sondage::register_method()] is named
#'   `"pps_<name>"` or `"balanced_<name>"`. "Registered methods" in
#'   [selection_methods] gives what its registration declares and why
#'   `draw()` refuses one whose `probabilities` tier is `"unknown"`.
#'
#' @param mos Measure of size, a bare column name. Required for built-in PPS
#'   methods and registered `pps_` methods. Optional for `cube`, `cube_wr`,
#'   `lpm2`, `scps`, and registered `balanced_` methods, which use equal
#'   inclusion probabilities, or equal expected hits for `cube_wr`, without
#'   it. A column name held in a variable is written
#'   `.data[[v]]`, here and in `prn`, `aux` and `spread`. A quoted string is
#'   refused. A unit of size zero is never selected in a stratum drawn by
#'   size, and `execute()` warns about it (`samplyr_warning_mos_zero`). A
#'   stratum whose `n` is `Inf` reads no size, so its sizes may be zero,
#'   missing, or differ between the rows of a cluster. The column must
#'   still exist and hold no negative or infinite value.
#' @param prn Permanent random numbers for sample coordination, a bare
#'   numeric column with values in the open interval (0, 1) and no missing
#'   values. Supported by `"srswor"`, `"bernoulli"`, `"pps_poisson"`,
#'   `"pps_sps"`, `"pps_pareto"`, and `"scps"`. The sample is then
#'   deterministic for a given set of PRN values, which coordinates samples
#'   across survey occasions. With `"srswor"` each pool takes the units with
#'   the smallest PRNs, ties going to the earlier row, so draws on the same
#'   PRNs are nested in `n` and a reserve is released in PRN order.
#'   With `"scps"` it is also fixed by the order the pool's units are
#'   visited in, the frame's row order or the `control` order, so
#'   coordinated draws need the same order. Keeping two samples apart
#'   needs an update of the PRNs that depends on the method, `1 - prn` for
#'   `"srswor"`, `"pps_sps"`, `"pps_pareto"` and `"scps"`. `vignette("design-semantics")`
#'   gives the rules. PRNs are continuous uniforms. The chances of the
#'   stages of a design multiply only when each stage draws independently
#'   of the stages above it, so each stage needs PRNs of its own. A stage
#'   whose PRN equals, on any row, the one its unit was selected on at a
#'   stage above is refused, whatever the column is called, unless either
#'   stage takes that unit with certainty, as a census does, or no
#'   selection can reach the row. A later phase is checked against the PRNs
#'   its rows were selected on, in every phase before it. Below a stage that
#'   can select a unit more than once, every hit of a unit draws on the
#'   same PRNs unless the frame lists each hit apart, so the sample keeps
#'   its weights but has no variance export.
#' @param aux Cube balancing declarations for `method = "cube"`, balancing
#'   variables for `"cube_wr"`, which takes no [bound()] marker, or ordinary
#'   balancing variables for a registered balanced method that declares
#'   `supports_aux = TRUE`. Bare numeric columns, such as
#'   `aux = c(income, pop_density)`, request approximate Horvitz-Thompson
#'   total balance. A [bound()] marker requests adjacent-integer count bounds
#'   for every observed category, as in
#'   `aux = c(income, bound(region), bound(urban_rural))`, with a separate
#'   `bound()` for each marginal constraint. With `cluster_by()`, ordinary
#'   auxiliary values are summed to cluster level, while bound variables
#'   must be constant within each cluster.
#' @param spread Spatial coordinates for `method = "lpm2"` or `"scps"`, or
#'   for a registered balanced method declaring `supports_spread = TRUE`,
#'   which requires them. Bare numeric columns such as
#'   `spread = c(longitude, latitude)`, finite, with no missing values, and
#'   placed on comparable scales. With `cluster_by()`, coordinates must be
#'   constant within each cluster.
#' @param round Rounding when `frac` is converted to the sample size of a
#'   fixed-size method. One of:
#'   - `"up"` (default): ceiling, the SAS SURVEYSELECT default.
#'   - `"down"`: floor.
#'   - `"nearest"`: nearest integer, halves up, as SPSS rounds a rate.
#'
#'   An `n` given directly is not rounded. A product within floating-point
#'   error of an integer counts as that integer, so `frac = 0.07` of 100
#'   units draws 7 under every rule. After rounding, every stratum or group
#'   receives at least 1 unit. When that takes every pool whole, [execute()]
#'   warns with `samplyr_warning_census`. A random-size method, built in or
#'   registered with `fixed_size = FALSE`, takes the expected size
#'   `N * frac` unrounded, which may be fractional or below 1.
#'
#' @param control <[`data-masking`][dplyr::dplyr_data_masking]> Variables for
#'   sorting the frame before selection. Can be:
#'   - A single variable: `control = region`
#'   - Multiple variables: `control = c(region, district)`
#'   - With [serp()] for serpentine sorting: `control = serp(region, district)`
#'   - With [dplyr::desc()] for descending: `control = c(region,
#'     desc(population))`
#'   - Mixed: `control = c(region, serp(district, commune), desc(size))`
#'
#'   Character values sort by their bytes in UTF-8, as in the C locale, so
#'   the order and the sample do not depend on the session locale. Missing
#'   values sort last, also under `desc()`. Ties keep the frame's order. See
#'   the "Control sorting" section.
#'
#' @param certainty_size For PPS methods, units with MOS >= this value are
#'   selected with certainty (probability 1), and once under a method that
#'   can take a unit more than once. A scalar
#'   for all strata, or a data frame with the stratification columns and a
#'   `certainty_size` column. Certainty units are removed from the frame
#'   before probability sampling, which draws the remaining sample size.
#'   Mutually exclusive with `certainty_prop`. Equivalent to SAS
#'   SURVEYSELECT `CERTSIZE=`.
#'
#' @param certainty_prop For PPS methods, units whose
#'   MOS share (MOS_i / sum(MOS)) >= this value are selected with certainty.
#'   A scalar strictly between 0 and 1, or a data frame with the
#'   stratification columns and a `certainty_prop` column. Shares are
#'   recomputed after removing certainty units, until no new unit qualifies.
#'   Mutually exclusive with `certainty_size`.
#'
#' @param certainty_overflow What to do when certainty units exceed the
#'   target sample size of a sampling pool (a stratum within its parent,
#'   when applicable). One of:
#'   - `"error"` (default): stop with an error.
#'   - `"allow"`: permit a census above the target only when every unit in
#'     that pool is certain. All units in the pool get stage weight 1.
#'
#'   Under either setting, certainty units that exactly exhaust or exceed
#'   the target are refused if any noncertainty units remain in the pool,
#'   because those units would have zero inclusion probability.
#'
#' @param on_empty What to do when this stage selects nothing or has nothing
#'   to select from: a random-size method (`bernoulli`, `pps_poisson`, or a
#'   custom method registered with `fixed_size = FALSE`) that selects zero
#'   units in a stratum or the whole frame, or a unit selected at the
#'   previous stage with no rows in this stage's frame, such as a household
#'   with no eligible member. One of:
#'   - `"error"` (default): stop with an error. Zero selections usually
#'     signal a design problem, such as a sampling fraction or a stratum
#'     that is too small.
#'   - `"warn"`: warn and keep the empty selection.
#'   - `"silent"`: keep the empty selection without a message, at the
#'     draw or at export.
#'
#'   An empty selection is a valid realization of a random-size design. It
#'   contributes zero to Horvitz-Thompson totals, so estimates over repeated
#'   executions remain unbiased. Later stages of a multi-stage design then
#'   have nothing to select from, and the sample is empty. `"warn"` and
#'   `"silent"` are meant for simulation and replicated runs, so check
#'   `nrow()` before analyzing a single realization.
#'
#'   A selected unit with no rows in the next frame is refused under
#'   `"error"` and kept with nothing under it otherwise. This holds for a
#'   unit verified to have nothing to sample. A unit that could not be
#'   listed or reached is nonresponse, which `on_empty` does not treat. It
#'   is recorded with `response_status` ([units_not_fielded]). When every
#'   selected unit is empty, the stage gives a sample of no rows, and its
#'   export holds one zero row for each of them. The frame digest is not
#'   extended to such a stage, with a warning.
#'   `on_empty` belongs to the design, so a unit found empty only once the
#'   earlier stages are drawn needs the design declared again with it. The
#'   earlier stages executed again with the seed they were drawn with select
#'   the same units.
#'   [execution_conditions] gives how such a unit is
#'   carried, and why a replicated execution with empty replicates cannot
#'   be continued.
#' @param on_capped What to do when a fixed take `n`, drawn without
#'   replacement, exceeds the units of a pool, such as a take of 12
#'   households in an EA that lists 10. One of:
#'   - `"warn"` (default): take every unit of the pool and warn with
#'     `samplyr_warning_size_capped` (or `samplyr_warning_census` when every
#'     pool of the stage is exhausted). The inclusion probabilities describe
#'     that take-all rule, so the weights stay valid.
#'   - `"error"`: refuse before anything is drawn, naming the stage and the
#'     short pools.
#'
#'   `"error"` is refused with a random-size method, a method with
#'   replacement, or `frac`, where no fixed take can fall short.
#'   [execution_conditions] gives which pools the check covers and when it
#'   runs.
#'
#' @return A modified `sampling_design` object with selection parameters specified.
#'
#' @details
#' # Sizes from svyplan
#'
#' A svyplan size or plan object is converted through svyplan's documented
#' coercions, stage by stage for cluster and stratified multi-stage plans.
#' An allocation from [svyplan::n_alloc()] or [svyplan::n_alloc_joint()]
#' that plans PSUs gives stage 1 its whole PSU counts (`n_1_int`) and each
#' later stage k its whole take per parent unit (`take_k_int`), up to the
#' plan's `stages`. These are keyed by stratum, so each later stage repeats
#' the `stratify_by()` of stage 1, since strata do not carry over from one
#' stage to the next. A plan giving one size for a stage stratified without
#' `alloc` is refused rather
#' than taken in every stratum. A plan for a stage stratified by several
#' variables is matched on those columns of its table, which svyplan
#' carries from the frame's character and factor columns, and a plan
#' without them is refused.
#' A stratum that a one-stage allocation marks `take_all` is given as
#' `Inf`, so it is enumerated in the frame the design runs on.
#' A precision assessment from a `prec_*()` function is not a size and is
#' refused. So is an [svyplan::n_panel()] plan, which sizes a whole panel,
#' and the refusal names the count to pass instead. A fixed panel issues
#' `ceiling(plan$n_issued)` units. A rotating panel is issued selection by
#' selection, and how many units its startup takes depends on its `start`
#' and `rotation`, which [svyplan::design_schedule()] resolves. Each
#' selection's `operational_issue` in the schedule's `selections` table is
#' the count to draw, a count of PSUs when the schedule was built with
#' `take`, and with subrounds the sum of each panel's rounded issue.
#' [rotation_program()] checks the count against the schedule.
#'
#' ```r
#' issue <- with(schedule$selections, setNames(operational_issue, selection))
#' startup <- sampling_design() |> draw(n = issue[["startup"]])
#' ```
#'
#' The planning choices are covered in
#' `vignette("joint-allocation", package = "svyplan")`.
#'
#' A certainty-aware [svyplan::n_alloc_joint()] plan, solved with a `psu`
#' register carrying `psu_id`, is given at a clustered stage 1 stratified by
#' the plan's one stratum column, and again at stage 2 for the per-PSU
#' takes. The takes may also come lower, below stages that keep one unit of
#' each PSU, such as `draw(n = 1)` of a segment per EA, and are then taken
#' inside that unit. Stage 1 takes every certainty PSU and draws exactly the
#' plan's remainder per stratum. A plan solved with `n_psu_per_zone = 2`
#' draws two PSUs from each of its zones instead, records the zone in
#' `.zone_1`, and exports one variance stratum per zone. With
#' `n_psu_per_zone = 1` it draws one PSU per zone, records the plan's
#' variance group in `.variance_group_1`, and exports the groups as variance
#' strata ([variance_estimation]). Stage 1's method must be
#' `pps_systematic`, `pps_brewer`, `pps_cps` or `pps_sampford`, with `mos`
#' equal to the register's `N`. The frame's PSU ids are matched to `psu_id`
#' by value, so both must be numbers or both labels, and 64-bit integer ids
#' (bit64) are matched exactly. A design file holds such ids only from
#' -2^53 to 2^53 ([write_design()]). The take stage selects
#' by `srswor` or `systematic`, and stratifying there requires an `alloc`
#' method. Arguments the plan owns (`frac`, `certainty_size`,
#' `certainty_prop`, `min_n`, `max_n`, and at stage 1 `alloc`) are refused
#' alongside it. [svyplan::merge_psus()] merges PSUs smaller than the take.
#'
#' # Certainty selection
#'
#' In PPS without-replacement sampling, very large units can have
#' theoretical inclusion probabilities above 1. Certainty selection takes
#' them with probability 1 before sampling the remainder, and marks them in
#' the `.certainty_k` column described in [sample_columns]. It is available
#' for the WOR PPS methods (`pps_systematic`, `pps_brewer`, `pps_cps`,
#' `pps_sampford`, `pps_poisson`, `pps_sps`, `pps_pareto`), for the methods
#' that can take a unit more than once (`pps_multinomial`, `pps_chromy`,
#' `pps_systematic_mr`), and for methods registered with `type = "wor"` or
#' `"wr"`. A pool censused under
#' `certainty_overflow = "allow"` has stage weight 1, but in a multi-stage
#' design the final `.weight` can still exceed 1 because it compounds all
#' stage weights.
#'
#' Without a declared rule, the fixed-size methods spread `n` by
#' `sondage::inclusion_prob()`. A unit whose share of its pool's size is above
#' `1 / n` gets chance 1, and the rest of the take is spread over the other
#' units, repeatedly until no chance exceeds 1. Such units are selected with
#' certainty, marked in `.certainty_k`, and counted in `n`. [execute()] reports
#' them with `samplyr_message_certainty_selected`. Rounding can leave a chance
#' that is whole in exact arithmetic slightly off, as for a unit whose share is
#' exactly `1 / n`, so a chance within about 1e-10 of a whole number of at least
#' one is taken as that number, for inclusion probabilities and expected hits
#' alike. The other chances of its pool are scaled so that the pool keeps its
#' take. Where they cannot keep it, a balanced draw is refused and the other
#' methods take the chances as computed. Poisson sampling, whose size is random,
#' takes them as computed in every case. `certainty_size` and
#' `certainty_prop` state a rule in the design instead, which also lets the
#' threshold sit below 1. A unit drawn with chance 0.98 is in practice a
#' certainty unit with an unstable weight.
#'
#' A method that can take a unit more than once needs no rule, since a large
#' unit gets several hits, each with a subsample of its own at the next
#' stage. Under `certainty_size` or `certainty_prop` such a unit is taken
#' once instead, with weight 1, and the remaining `n - n_c` hits are drawn by
#' the method over the remaining sizes, where a unit can still be hit more
#' than once. A certainty PSU then has one subsample at the next stage. When
#' the size measure counts the units below, a take of `m` per hit is
#' self-weighting, and a certainty PSU keeps the same weight if its take is
#' `m` times its size over the remainder's interval, the remaining size
#' total divided by `n - n_c`. The export treats the certainty units as a
#' take-all stratum and the remaining hits as drawn with replacement.
#' `pps_systematic_mr` with `certainty_size` corresponds to SAS SURVEYSELECT
#' `METHOD=PPS_SYS` with `CERTSIZE=`, and `pps_multinomial` to
#' `METHOD=PPS_WR`. SAS has no `CERTSIZE=P=` for these methods, and no
#' certainty option for its Chromy method.
#'
#' With `pps_poisson`, both `n` and `frac` give a target expected total
#' that includes certainty units, `frac` as the unrounded `frac * N` over
#' the original pool. After `n_cert` certainty units are
#' selected, the remaining probabilities are
#' `pmin(1, (target - n_cert) * mos / sum(mos))` over the remaining units'
#' sizes. Thus `n = 5` and `frac = 0.5` on ten units give the same
#' probabilities, with or without a certainty rule. Clipping at one does not
#' redistribute the excess to other units, so the expected size can fall
#' below the target. [frame_summary()] reports both `n_target` and
#' `n_expected`.
#'
#' # Control sorting
#'
#' Control sorting orders the frame before selection, giving implicit
#' stratification with the systematic and sequential methods (`systematic`,
#' `pps_systematic`, `pps_systematic_mr`, `pps_chromy`), where the sample
#' spreads evenly across the sorted variables. Other methods accept `control`
#' but get no implicit stratification from it. The sort can change which units a
#' given seed draws, but the sample does not spread over the sorted variables. A
#' coordinated `pps_sps` draw with `prn`, for example, keeps nothing of a sort
#' by district. "Spreading the sample" in [selection_methods] compares the sort
#' with the other ways to spread a sample.
#'
#' Nested sorting (the default, `control = c(var1, var2, var3)`) sorts
#' ascending by each variable in turn. Serpentine sorting
#' (`control = serp(var1, var2, var3)`) alternates direction at each
#' hierarchy level, which minimizes the jumps between adjacent units. For a
#' geographic hierarchy, the last district of region 1 is then adjacent to
#' the last district of region 2.
#'
#' With [stratify_by()], sorting is applied within each stratum, combining
#' explicit stratification for variance control with implicit
#' stratification for sample spread.
#'
#' @examples
#' # Simple random sample of 100 EAs
#' sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 1)
#'
#' # Stratified with different sizes per stratum (data frame)
#' region_sizes <- data.frame(
#'   region = levels(bfa_eas$region),
#'   n = c(20, 12, 25, 18, 22, 16, 14, 15, 20, 18, 12, 10, 8)
#' )
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = region_sizes) |>
#'   execute(bfa_eas, seed = 123)
#'
#' # PPS with certainty selection: EAs above 800 households are taken for
#' # sure, the rest drawn with probability proportional to size
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 100, method = "pps_brewer", mos = households,
#'        certainty_size = 800) |>
#'   execute(bfa_eas, seed = 3)
#'
#' # Systematic PPS on a frame sorted by province and commune, as many
#' # household survey protocols ask, which spreads the EAs over both
#' sampling_design() |>
#'   stratify_by(region, urban_rural) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 2, method = "pps_systematic", mos = households,
#'        control = c(province, commune)) |>
#'   execute(bfa_eas, seed = 7)
#'
#' # Bernoulli sampling with expected n (converted to frac = 500/N)
#' sampling_design() |>
#'   draw(n = 500, method = "bernoulli") |>
#'   execute(bfa_eas, seed = 42)
#'
#' # Systematic PPS with minimum replacement (SAS PPS_SYS). The largest EA
#' # of Poura holds more than an eighth of its households, so it expects
#' # 1.74 of 8 hits and is drawn once or twice, here twice. Each hit is a
#' # row, numbered by `.draw_1`, with weight 1 / 1.74.
#' poura <- subset(bfa_eas, commune == "Poura")
#' poura_sample <- sampling_design() |>
#'   draw(n = 8, method = "pps_systematic_mr", mos = households) |>
#'   execute(poura, seed = 1)
#' as.data.frame(poura_sample)[c("ea_id", "households", ".draw_1", ".weight")]
#'
#' @references
#' Deville, J.-C. and \enc{Tillé}{Tille}, Y. (2004). Efficient balanced
#' sampling: the cube method. *Biometrika*, 91(4), 893-912.
#'
#' \enc{Grafström}{Grafstrom}, A. (2012). Spatially correlated Poisson
#' sampling. *Journal of Statistical Planning and Inference*, 142(1),
#' 139-147. \doi{10.1016/j.jspi.2011.07.003}
#'
#' \enc{Grafström}{Grafstrom}, A., \enc{Lundström}{Lundstrom}, N. L. P. and
#' Schelin, L. (2012). Spatially balanced sampling through the pivotal method.
#' *Biometrics*, 68(2), 514-520. \doi{10.1111/j.1541-0420.2011.01699.x}
#'
#' Ohlsson, E. (1995). Coordination of samples using permanent random
#' numbers. In Cox, B. G. et al. (eds.), *Business Survey Methods*, 153-169.
#' Wiley. \doi{10.1002/9781118150504.ch9}
#'
#' Williams, R. L. and Chromy, J. R. (1980). SAS sample selection MACROS.
#' *Proceedings of the Fifth Annual SAS Users Group International
#' Conference*, 392-396.
#'
#' @seealso
#' [sampling_design()] for creating designs,
#' [stratify_by()] for stratification,
#' [cluster_by()] for clustering,
#' [execute()] for running designs,
#' [serp()] for serpentine sorting,
#' [variance_estimation] for how each method's variance is estimated
#'
#' @family design specification
#' @export
draw <- function(
  .data,
  n = NULL,
  frac = NULL,
  ...,
  min_n = NULL,
  max_n = NULL,
  reserve = NULL,
  method = "srswor",
  mos = NULL,
  prn = NULL,
  aux = NULL,
  spread = NULL,
  round = "up",
  control = NULL,
  certainty_size = NULL,
  certainty_prop = NULL,
  certainty_overflow = "error",
  on_empty = "error",
  on_capped = "warn"
) {
  # Match all modifiers after `...` exactly.
  check_keyword_args(
    enquos(...),
    c(
      "min_n",
      "max_n",
      "reserve",
      "method",
      "mos",
      "prn",
      "aux",
      "spread",
      "round",
      "control",
      "certainty_size",
      "certainty_prop",
      "certainty_overflow",
      "on_empty",
      "on_capped"
    ),
    # An allocation is declared with the strata it splits the take over,
    # and panels with the sample they partition.
    elsewhere = c(
      alloc = "stratify_by",
      variance = "stratify_by",
      cost = "stratify_by",
      cv = "stratify_by",
      importance = "stratify_by",
      power = "stratify_by",
      variance_strata = "stratify_by",
      panels = "execute",
      panel_stage = "execute"
    )
  )
  if (is.data.frame(.data)) {
    abort_frame_misplaced("draw")
  }
  if (!is_sampling_design(.data)) {
    abort_samplyr(
      "{.arg .data} must be a {.cls sampling_design} object",
      class = "samplyr_error_design_expected"
    )
  }
  check_stage_open(.data, "draw")

  mos_quo <- enquo(mos)
  mos_name <- if (quo_is_null(mos_quo)) {
    NULL
  } else {
    draw_column_name(quo_get_expr(mos_quo), quo_get_env(mos_quo), "mos")
  }

  prn_quo <- enquo(prn)
  prn_name <- if (quo_is_null(prn_quo)) {
    NULL
  } else {
    draw_column_name(quo_get_expr(prn_quo), quo_get_env(prn_quo), "prn")
  }

  control_quo <- enquo(control)
  control_quos <- if (quo_is_null(control_quo)) {
    NULL
  } else {
    control_expr <- quo_get_expr(control_quo)
    control_env <- quo_get_env(control_quo)

    if (is_call(control_expr, "c")) {
      lapply(as.list(control_expr)[-1], function(expr) {
        new_quosure(expr, control_env)
      })
    } else {
      list(control_quo)
    }
  }

  aux_spec <- parse_balanced_aux(enquo(aux))
  aux_names <- aux_spec$aux
  bound_names <- aux_spec$bounds
  spread_names <- parse_draw_variables(enquo(spread), "spread")

  resolved_method <- resolve_draw_method(method)
  method <- resolved_method$method
  custom_spec <- resolved_method$custom_spec

  valid_round <- c("up", "down", "nearest")
  if (!is_character(round) || length(round) != 1) {
    abort_samplyr(
      "{.arg round} must be a single character string",
      class = "samplyr_error_draw_argument"
    )
  }
  round <- with_error_class(
    rlang::arg_match(round, valid_round),
    "samplyr_error_draw_argument"
  )

  current <- .data$current_stage
  if (current < 1 || current > length(.data$stages)) {
    abort_internal(
      "Invalid design state: no current stage",
      call = current_env()
    )
  }

  current_stage <- .data$stages[[current]]
  has_alloc <- !is_null(current_stage$strata) &&
    !is_null(current_stage$strata$alloc)

  strata_vars <- current_stage$strata$vars

  # Keep the plan: the certainty bridge replaces `n` with counts or NULL.
  check_svyplan_size(n)
  from_plan <- is_svyplan_size(n)
  plan <- n
  # A certainty plan is fielded from its own classification, never coerced.
  certainty_plan <- NULL
  if (is_certainty_alloc_plan(n)) {
    if (current == 1L && !is_null(current_stage$clusters)) {
      bridge <- certainty_bridge_spec(
        plan = n,
        strata_vars = strata_vars,
        cluster_vars = current_stage$clusters$vars,
        method = method,
        certainty_size = certainty_size,
        certainty_prop = certainty_prop,
        min_n = min_n,
        max_n = max_n,
        has_alloc = has_alloc
      )
      certainty_plan <- bridge$spec
      n <- bridge$n_total
      check_variance_strata_plan(current_stage$strata, certainty_plan)
    } else if (current >= 2L && takes_one_per_parent(.data, 2L, current - 1L)) {
      certainty_plan <- certainty_take_spec(
        plan = n,
        design = .data,
        method = method,
        mos = mos_name,
        frac = frac,
        certainty_size = certainty_size,
        certainty_prop = certainty_prop,
        min_n = min_n,
        max_n = max_n,
        has_alloc = has_alloc,
        strata_vars = strata_vars,
        clustered = !is_null(current_stage$clusters),
        stage = current
      )
      n <- NULL
    }
  }

  n <- coerce_svyplan_n(
    n,
    stage_index = current,
    clustered = !is_null(current_stage$clusters),
    strata_vars = strata_vars
  )
  # Only draw() knows a scalar came from a plan.
  if (
    from_plan &&
      !is.data.frame(n) &&
      length(n) == 1L &&
      is_null(names(n)) &&
      !is_null(strata_vars) &&
      !has_alloc
  ) {
    abort_samplyr(
      c(
        "{.fn draw} got one sample size ({n}) from an svyplan plan at a stage
         stratified by {.val {strata_vars}} with no {.arg alloc}.",
        "x" = "Without {.arg alloc} a single {.arg n} is taken in every
               stratum, which multiplies the planned size by the number of
               strata.",
        "i" = "Add {.arg alloc} to {.fn stratify_by} to distribute it, or
               plan per stratum with {.fn svyplan::n_alloc}.",
        "i" = "To take {n} in every stratum on purpose, pass
               {.code n = {n}}."
      ),
      class = "samplyr_error_svyplan_total_per_stratum"
    )
  }
  if (from_plan && !is_null(names(n)) && is_null(strata_vars)) {
    abort_plan_unstratified(.data, current)
  }
  # A plan keys several strata only through the columns its table carries.
  if (
    from_plan &&
      !is.data.frame(n) &&
      !is_null(names(n)) &&
      length(strata_vars) > 1L
  ) {
    problem <- svyplan_strata_key_problem(as.data.frame(plan), strata_vars)
    abort_samplyr(
      c(
        "This svyplan plan does not name the strata of this stage, which is
         stratified by {.val {strata_vars}}.",
        "x" = if (!is_null(problem$missing)) {
          "The plan's table has no column {.val {problem$missing}}."
        } else {
          "Columns {.val {strata_vars}} of the plan's table do not tell its
           strata apart."
        },
        "i" = "svyplan carries the frame's character and factor columns into
               the plan. An integer code, such as a region number, is
               carried once converted with {.fn factor} in the svyplan
               frame.",
        "i" = "Or stratify by the one column the plan was built on, for
               example a combined {.code paste(region, urban_rural)}."
      ),
      class = "samplyr_error_svyplan_multivariable_strata"
    )
  }
  valid_on_empty <- c("warn", "error", "silent")
  if (
    !is_character(on_empty) ||
      length(on_empty) != 1 ||
      !on_empty %in% valid_on_empty
  ) {
    abort_samplyr(
      "{.arg on_empty} must be one of {.val {valid_on_empty}}",
      class = "samplyr_error_draw_argument"
    )
  }

  certainty_overflow <- with_error_class(
    rlang::arg_match(certainty_overflow, c("error", "allow")),
    "samplyr_error_draw_argument"
  )
  on_capped <- with_error_class(
    rlang::arg_match(on_capped, c("warn", "error")),
    "samplyr_error_draw_argument"
  )

  validate_draw_configuration(
    n = n,
    frac = frac,
    method = method,
    mos = mos_name,
    prn = prn_name,
    min_n = min_n,
    max_n = max_n,
    certainty_size = certainty_size,
    certainty_prop = certainty_prop,
    round = round,
    certainty_overflow = certainty_overflow,
    on_empty = on_empty,
    on_capped = on_capped,
    reserve = reserve,
    has_alloc = has_alloc,
    alloc = current_stage$strata$alloc,
    strata_vars = strata_vars,
    aux = aux_names,
    bounds = bound_names,
    spread = spread_names,
    custom_spec = custom_spec,
    certainty_plan = certainty_plan,
    parent_vars = collect_ancestor_cluster_vars(.data, current)
  )
  # A count that passed as whole, such as (0.3 / 0.1) * 10, is stored whole,
  # so every method and allocation reads the same number.
  if (!n_is_expected_size(method, custom_spec, has_alloc)) {
    n <- round_whole_counts(n)
  }
  min_n <- round_whole_counts(min_n)
  max_n <- round_whole_counts(max_n)
  if (is.double(reserve) && all(is.finite(reserve))) {
    reserve <- round(reserve)
  }

  check_variance_family(custom_spec$variance_family, method)
  draw_spec <- new_draw_spec(
    n = n,
    frac = frac,
    method = method,
    mos = mos_name,
    prn = prn_name,
    aux = aux_names,
    bounds = bound_names,
    spread = spread_names,
    min_n = min_n,
    max_n = max_n,
    round = round,
    control = control_quos,
    certainty_size = certainty_size,
    certainty_prop = certainty_prop,
    certainty_overflow = certainty_overflow,
    certainty_plan = certainty_plan,
    on_empty = on_empty,
    on_capped = on_capped,
    reserve = if (is_null(reserve)) {
      NULL
    } else if (is.infinite(reserve)) {
      Inf
    } else {
      as.integer(round(reserve))
    },
    method_type = custom_spec$type,
    method_fixed = custom_spec$fixed_size,
    method_variance = custom_spec$variance_family,
    method_probabilities = custom_spec$probabilities,
    method_implementation = method_implementation_hash(custom_spec),
    method_supports_strata = custom_spec$supports_strata
  )

  check_variance_strata_method(current_stage$strata, draw_spec)
  .data$stages[[current]]$draw_spec <- draw_spec
  check_one_reserve_stage(.data$stages)
  if (from_plan) {
    warn_reserve_plan_rates(
      plan,
      reserve,
      stage_index = current,
      clustered = !is_null(current_stage$clusters)
    )
  }
  .data$validated <- FALSE
  .data
}

#' Refuse a reserve on more than one stage
#'
#' A settlement closes one stage's lists. Version 1 settles one stage per
#' design, so a second reserve has no settlement to go with it.
#' @noRd
check_one_reserve_stage <- function(stages, call = caller_env()) {
  has_reserve <- vapply(
    stages,
    function(stage) !is_null(stage$draw_spec$reserve),
    logical(1)
  )
  if (sum(has_reserve) <= 1L) {
    return(invisible(NULL))
  }
  labels <- vapply(
    which(has_reserve),
    function(i) stages[[i]]$label %||% paste("Stage", i),
    character(1)
  )
  abort_samplyr(
    c(
      "Only one stage of a design can carry a {.arg reserve}.",
      "x" = "Stages {.val {labels}} each set one."
    ),
    call = call,
    class = "samplyr_error_draw_argument"
  )
}

#' @noRd
quo_is_null <- function(quo) {
  is_null(rlang::quo_get_expr(quo))
}

#' Parse bare variables from a data-masked draw argument
#' @noRd
parse_draw_variables <- function(
  quo,
  arg,
  class = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (quo_is_null(quo)) {
    return(NULL)
  }
  expr <- quo_get_expr(quo)
  terms <- if (is_call(expr, "c", ns = "")) as.list(expr)[-1] else list(expr)
  if (length(terms) == 0) {
    abort_samplyr(
      "{.arg {arg}} must contain bare column names, for example {.code {arg} = c(x, y)}.",
      class = class %||% "samplyr_error_draw_argument"
    )
  }
  unique(vapply(
    terms,
    function(term) {
      draw_column_name(term, quo_get_env(quo), arg, class, call = call)
    },
    character(1)
  ))
}

#' The column one term of a data-masked argument names
#'
#' A bare name, `.data$x`, or `.data[[v]]` with `v` evaluated in `env`, the
#' forms every verb that takes columns accepts. `NULL` for anything else,
#' which the caller refuses in its own words.
#' @noRd
column_term_name <- function(term, env) {
  if (is.symbol(term)) {
    return(as.character(term))
  }
  if (is_call(term, "[[") && identical(term[[2L]], quote(.data))) {
    name <- rlang::eval_bare(term[[3L]], env)
    if (is.character(name) && length(name) == 1L && !is.na(name)) {
      return(name)
    }
    return(NULL)
  }
  if (
    is_call(term, "$") &&
      identical(term[[2L]], quote(.data)) &&
      is.symbol(term[[3L]])
  ) {
    return(as.character(term[[3L]]))
  }
  NULL
}

#' The column a data-masked draw argument names
#'
#' A string is refused here, where the mistake is made, rather than failing
#' at execution as a missing column called `"households"`.
#' @noRd
draw_column_name <- function(
  term,
  env,
  arg,
  class = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  name <- column_term_name(term, env)
  if (!is_null(name)) {
    return(name)
  }
  if (is.character(term) && length(term) == 1L) {
    abort_samplyr(
      c(
        "{.arg {arg}} takes a column, not a string.",
        "i" = "Write {.code {arg} = {term}}, or {.code {arg} = .data[[v]]}
               when the column name is held in a variable {.var v}."
      ),
      class = class %||% "samplyr_error_draw_string_column"
    )
  }
  abort_samplyr(
    c(
      "{.arg {arg}} must name columns: bare names, or {.code .data[[v]]}
       for a name held in a variable.",
      "x" = "Got {.code {as_label(term)}}."
    ),
    class = class %||% "samplyr_error_draw_argument"
  )
}

#' Parse ordinary cube auxiliaries and bound() markers
#' @noRd
parse_balanced_aux <- function(quo) {
  rlang::local_error_call(caller_env())
  if (quo_is_null(quo)) {
    return(list(aux = NULL, bounds = NULL))
  }
  expr <- quo_get_expr(quo)
  terms <- if (is_call(expr, "c", ns = "")) as.list(expr)[-1] else list(expr)
  if (length(terms) == 0) {
    abort_samplyr(
      "{.arg aux} must contain at least one column or {.fn bound} marker.",
      class = "samplyr_error_draw_argument"
    )
  }

  aux <- character(0)
  bounds <- character(0)
  env <- quo_get_env(quo)
  for (term in terms) {
    if (is_call(term, "bound", ns = marker_namespaces)) {
      args <- as.list(term)[-1]
      if (length(args) != 1L) {
        abort_samplyr(
          "{.fn bound} must contain exactly one column. Use separate calls for separate margins.",
          class = "samplyr_error_draw_argument"
        )
      }
      bounds <- c(bounds, draw_column_name(args[[1]], env, "aux"))
      next
    }
    if (is.symbol(term) || is.character(term) || is_call(term, c("[[", "$"))) {
      aux <- c(aux, draw_column_name(term, env, "aux"))
      next
    }
    abort_samplyr(
      c(
        "Unsupported expression in {.arg aux}: {.code {as_label(term)}}.",
        "i" = "Use bare numeric columns and single-column {.fn bound} markers."
      ),
      class = "samplyr_error_draw_argument"
    )
  }
  aux <- unique(aux)
  bounds <- unique(bounds)
  list(
    aux = if (length(aux) > 0) aux else NULL,
    bounds = if (length(bounds) > 0) bounds else NULL
  )
}

#' The method names a misspelled one was most likely meant to be
#'
#' The PPS methods share a prefix, so `"brewer"` means `"pps_brewer"`. Otherwise
#' every name within two edits of the smallest distance found: `"srswo"` is
#' one edit from both `"srswor"` and `"srswr"`, and picking one of them would
#' be a guess.
#' @noRd
suggest_method_names <- function(name, candidates, max_dist = 2L) {
  prefixed <- paste0("pps_", name)
  if (prefixed %in% candidates) {
    return(prefixed)
  }
  distances <- as.integer(utils::adist(name, candidates, ignore.case = TRUE))
  best <- min(distances)
  if (best > max_dist) {
    return(character(0))
  }
  candidates[distances == best]
}

#' @noRd
resolve_draw_method <- function(method, call = rlang::caller_env()) {
  if (!is_character(method) || length(method) != 1 || is.na(method)) {
    abort_samplyr(
      "{.arg method} must be a single character string",
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }

  if (method %in% valid_builtin_methods) {
    if (method %in% names(builtin_method_aliases)) {
      method <- unname(builtin_method_aliases[[method]])
    }
    return(list(method = method, custom_spec = NULL))
  }

  if (!is_custom_method(method)) {
    meant <- suggest_method_names(method, valid_builtin_methods)
    abort_samplyr(
      c(
        "Unknown sampling method: {.val {method}}.",
        if (length(meant) > 0L) {
          c("i" = cli::format_inline("Did you mean {.val {meant}}?"))
        },
        "i" = "Built-in methods: {.val {valid_builtin_methods}}",
        "i" = "Custom methods can be registered via {.fn sondage::register_method}."
      ),
      class = "samplyr_error_unknown_method",
      call = call
    )
  }

  custom_spec <- custom_method_spec(method)
  prefix <- custom_method_prefix(method)
  expected_prefix <- if (is_balanced_type(custom_spec$type)) {
    "balanced"
  } else {
    "pps"
  }
  if (!identical(prefix, expected_prefix)) {
    abort_samplyr(
      c(
        "Method {.val {method}} uses the wrong family prefix.",
        "i" = "Registered methods with {.code type = \"{custom_spec$type}\"} use the {.val {paste0(expected_prefix, '_')}} prefix.",
        "i" = "Use {.code method = \"{paste0(expected_prefix, '_', sondage_method_name(method))}\"}."
      ),
      call = call,
      class = "samplyr_error_unknown_method"
    )
  }
  if (identical(custom_spec$probabilities, "unknown")) {
    abort_unknown_probabilities(method, call = call)
  }

  list(method = method, custom_spec = custom_spec)
}

#' Whether `n` is an expected size, which may be fractional
#'
#' A random-size method, built in or registered with `fixed_size = FALSE`,
#' takes `n` as its expected sample size, so 2.6 is a valid request. A
#' fixed-size method and an allocation method need whole units.
#' @noRd
n_is_expected_size <- function(method, custom_spec, has_alloc) {
  !has_alloc &&
    (method %in% rs_poisson_methods || identical(custom_spec$fixed_size, FALSE))
}

#' Whole counts stored as whole numbers
#'
#' A plain numeric vector, or the `n` column of a table, is rounded. Values
#' reaching here passed the integer check, so rounding moves them by less
#' than its tolerance. Anything else, such as a svyplan plan, is returned.
#' @noRd
round_whole_counts <- function(x) {
  if (is.data.frame(x) && is.double(x[["n"]])) {
    x[["n"]] <- round(x[["n"]])
  } else if (is.double(x) && !is.object(x)) {
    x[] <- round(x)
  }
  x
}

#' Refuse a fractional `n` where whole units are required
#' @noRd
check_n_integer <- function(
  n,
  method,
  custom_spec,
  has_alloc,
  table = FALSE,
  call = caller_env()
) {
  top <- .Machine$integer.max
  if (any(n > top)) {
    abort_samplyr(
      c(
        "{.arg n} must be at most {top}, the largest integer R stores.",
        "x" = "Got {.val {max(n)}}."
      ),
      class = "samplyr_error_alloc_n_bounds",
      call = call
    )
  }
  if (
    length(n) == 0L ||
      n_is_expected_size(method, custom_spec, has_alloc) ||
      is_integerish_numeric(n)
  ) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      if (table) {
        "{.arg n} values must be integer-valued"
      } else {
        "{.arg n} must be integer-valued"
      },
      "i" = "Only a random-size method without {.arg alloc} takes a
             fractional {.arg n}, as an expected sample size."
    ),
    class = "samplyr_error_alloc_n_integer",
    call = call
  )
}

#' Strata a size table takes whole
#'
#' `Inf` in a named `n` or an `n` table takes every unit of that stratum in
#' the frame the stage runs on. Refused for a stage as a whole, for a total
#' an allocation method splits, and for a method that can select a unit
#' more than once. Returns the finite entries for the remaining checks.
#' @noRd
check_take_all <- function(
  n,
  method,
  custom_spec,
  has_alloc,
  table = FALSE,
  call = caller_env()
) {
  whole <- !is.na(n) & n == Inf
  if (!any(whole)) {
    return(n)
  }
  refuse <- function(message, extra = NULL) {
    abort_samplyr(
      c(
        message,
        "i" = "{.code Inf} goes in a named {.arg n} or an {.arg n} table, and
               takes every unit of its stratum.",
        extra
      ),
      class = "samplyr_error_alloc_n_non_finite",
      call = call
    )
  }
  if (!table && is_null(names(n))) {
    refuse(
      "{.arg n} must not be {.code Inf} for the whole stage.",
      c(
        "i" = "To take every unit of the stage, use
               {.code draw(frac = 1, method = \"srswor\")} without
               {.arg mos}."
      )
    )
  }
  if (has_alloc) {
    refuse(
      "{.arg n} is the total an allocation method splits, so it cannot hold
       {.code Inf}."
    )
  }
  replacement <- if (is_null(custom_spec)) {
    builtin_traits[[method]]$replacement
  } else if (identical(canonical_method_type(custom_spec$type), "wr")) {
    "with"
  }
  if (identical(replacement, "with") || identical(replacement, "minimum")) {
    refuse(
      "{.val {method}} can select a unit more than once, so it takes no
       stratum whole.",
      c(
        "i" = "A svyplan allocation gives its {.code take_all} strata as
               {.code Inf}."
      )
    )
  }
  n[!whole]
}

#' @noRd
validate_draw_df <- function(
  df,
  strata_vars = NULL,
  value_col,
  method = NULL,
  custom_spec = NULL,
  check_keys = TRUE,
  has_alloc = FALSE,
  call = rlang::caller_env()
) {
  if (!is.data.frame(df)) {
    abort_samplyr(
      "{.arg {value_col}} must be a data frame when providing stratum-specific values",
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }

  if (check_keys) {
    if (is_null(strata_vars)) {
      abort_internal(
        "Internal error: {.arg strata_vars} must be provided",
        call = call
      )
    }

    missing_vars <- setdiff(strata_vars, names(df))
    if (length(missing_vars) > 0) {
      message <- c(
        "Data frame for {.arg {value_col}} is missing stratification variable{?s}:",
        "x" = "{.val {missing_vars}}"
      )
      if (value_col %in% c("n", "frac")) {
        abort_samplyr(
          message,
          class = "samplyr_error_alloc_missing_columns",
          call = call
        )
      }
      abort_samplyr(message, call = call, class = "samplyr_error_draw_argument")
    }
  }

  if (!value_col %in% names(df)) {
    message <- "Data frame for {.arg {value_col}} must contain a {.val {value_col}} column"
    if (value_col %in% c("n", "frac")) {
      abort_samplyr(
        message,
        class = "samplyr_error_alloc_missing_value_column",
        call = call
      )
    }
    abort_samplyr(message, call = call, class = "samplyr_error_draw_argument")
  }

  if (check_keys) {
    key_df <- df[, strata_vars, drop = FALSE]
    if (anyNA(key_df)) {
      missing_key_cols <- strata_vars[vapply(key_df, anyNA, logical(1))]
      message <- c(
        "Data frame for {.arg {value_col}} has missing values in stratification keys.",
        "x" = "Columns with missing values: {.val {missing_key_cols}}"
      )
      if (value_col %in% c("n", "frac")) {
        abort_samplyr(
          message,
          class = "samplyr_error_alloc_missing_key_values",
          call = call
        )
      }
      abort_samplyr(message, call = call, class = "samplyr_error_draw_argument")
    }
    if (anyDuplicated(key_df) > 0) {
      message <- "Data frame for {.arg {value_col}} has duplicate rows for the same stratum"
      if (value_col %in% c("n", "frac")) {
        abort_samplyr(
          message,
          class = "samplyr_error_alloc_duplicate_keys",
          call = call
        )
      }
      abort_samplyr(message, call = call, class = "samplyr_error_draw_argument")
    }
  }

  values <- df[[value_col]]
  if (value_col == "n") {
    values <- check_take_all(
      values,
      method,
      custom_spec,
      has_alloc,
      table = TRUE,
      call = call
    )
  }
  if (value_col %in% c("n", "frac")) {
    # Every stratum taken whole leaves no finite value to check.
    whole_only <- value_col == "n" && length(values) == 0L && nrow(df) > 0L
    if (!whole_only && !is_finite_numeric(values)) {
      abort_samplyr(
        if (value_col == "n") {
          "{.arg n} values must be numbers, with no NA, NaN or {.code -Inf}"
        } else {
          "{.arg frac} values must be finite numbers (no NA/NaN/Inf)"
        },
        class = if (value_col == "n") {
          "samplyr_error_alloc_n_non_finite"
        } else {
          "samplyr_error_alloc_frac_non_finite"
        },
        call = call
      )
    }
  }

  if (value_col == "n") {
    if (any(values <= 0)) {
      abort_samplyr(
        c("{.arg n} values must be positive", take_none_hint("n", values)),
        class = "samplyr_error_alloc_n_bounds",
        call = call
      )
    }
    check_n_integer(
      values,
      method,
      custom_spec,
      has_alloc,
      table = TRUE,
      call = call
    )
  }

  if (value_col == "frac") {
    if (any(values <= 0)) {
      abort_samplyr(
        c(
          "{.arg frac} values must be positive",
          take_none_hint("frac", values)
        ),
        class = "samplyr_error_alloc_frac_bounds",
        call = call
      )
    }
    # Classify custom methods by their declared type.
    is_wor <- if (!is_null(custom_spec)) {
      custom_spec$type %in% c("wor", "balanced_wor")
    } else {
      !is_null(method) && !(method %in% multi_hit_methods)
    }
    if (is_wor && any(values > 1)) {
      abort_samplyr(
        "{.arg frac} cannot exceed 1 for without-replacement methods",
        class = "samplyr_error_alloc_frac_wor_bounds",
        call = call
      )
    }
  }

  invisible(NULL)
}

#' Refuse a named size vector whose names do not each name one stratum
#'
#' Allocation tables refuse duplicate keys. Indexing a named vector by name
#' takes the first match, so a repeated name would drop a request silently.
#' @noRd
check_allocation_names <- function(x, arg, call = caller_env()) {
  nms <- names(x)
  if (is_null(nms)) {
    return(invisible(NULL))
  }
  if (anyNA(nms) || any(nms == "")) {
    abort_samplyr(
      "Every element of a named {.arg {arg}} needs a stratum name.",
      class = "samplyr_error_alloc_invalid_input_type",
      call = call
    )
  }
  dup <- unique(nms[duplicated(nms)])
  if (length(dup) > 0L) {
    abort_samplyr(
      c(
        "Named {.arg {arg}} gives more than one value for the same stratum.",
        "x" = "Repeated: {.val {dup}}."
      ),
      class = "samplyr_error_alloc_duplicate_keys",
      call = call
    )
  }
  invisible(NULL)
}

#' @noRd
validate_draw_configuration <- function(
  n,
  frac,
  method,
  mos,
  prn,
  min_n,
  max_n,
  certainty_size,
  certainty_prop,
  round,
  certainty_overflow,
  on_empty,
  has_alloc,
  on_capped = "warn",
  reserve = NULL,
  strata_vars = NULL,
  aux = NULL,
  bounds = NULL,
  spread = NULL,
  custom_spec = NULL,
  warn_ignored = TRUE,
  certainty_plan = NULL,
  parent_vars = character(0),
  alloc = NULL,
  call = rlang::caller_env()
) {
  # A take stage stores no size: the plan supplies each pool's take.
  provides_take <- identical(certainty_plan$role, "take")
  n_is_df <- is.data.frame(n)
  frac_is_df <- is.data.frame(frac)

  if (n_is_df || frac_is_df) {
    if (is_null(strata_vars)) {
      # A table keyed on the parent's units is a take per parent.
      table <- if (n_is_df) n else frac
      arg <- if (n_is_df) "n" else "frac"
      keyed <- intersect(names(table), parent_vars)
      if (length(keyed) > 0L) {
        abort_samplyr(
          c(
            "{.arg {arg}} is keyed on {.field {keyed}}, the units the
             previous stage selected, but this stage is not stratified by
             {cli::qty(length(keyed))}{?it/them}.",
            "i" = "A take per parent unit is a stratified stage: add
                   {.code stratify_by({paste(keyed, collapse = ', ')})}
                   before this {.fn draw}, and {.arg {arg}} then gives each
                   unit its own take."
          ),
          class = "samplyr_error_draw_parent_keyed_take",
          call = call
        )
      }
      abort_samplyr(
        "Data frame for {.arg n} or {.arg frac} requires stratification. Use {.fn stratify_by} first.",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (n_is_df) {
      validate_draw_df(
        n,
        strata_vars = strata_vars,
        value_col = "n",
        method = method,
        custom_spec = custom_spec,
        check_keys = TRUE,
        has_alloc = has_alloc,
        call = call
      )
    }
    if (frac_is_df) {
      validate_draw_df(
        frac,
        strata_vars = strata_vars,
        value_col = "frac",
        method = method,
        custom_spec = custom_spec,
        check_keys = TRUE,
        call = call
      )
    }
  }

  validate_draw_args(
    n,
    frac,
    method,
    mos,
    has_alloc,
    n_is_df,
    frac_is_df,
    strata_vars = strata_vars,
    aux = aux,
    bounds = bounds,
    spread = spread,
    custom_spec = custom_spec,
    warn_ignored = warn_ignored,
    provides_take = provides_take,
    alloc = alloc,
    call = call
  )
  validate_bounds(
    min_n,
    max_n,
    has_alloc,
    has_frac = !is_null(frac),
    warn_ignored = warn_ignored,
    call = call
  )
  validate_certainty(
    certainty_size,
    certainty_prop,
    mos,
    method,
    strata_vars,
    is.data.frame(certainty_size),
    is.data.frame(certainty_prop),
    custom_spec = custom_spec,
    call = call
  )
  validate_prn(prn, method, custom_spec = custom_spec, call = call)

  choices <- list(
    round = c("up", "down", "nearest"),
    certainty_overflow = c("error", "allow"),
    on_empty = c("warn", "error", "silent"),
    on_capped = c("warn", "error")
  )
  values <- list(
    round = round,
    certainty_overflow = certainty_overflow,
    on_empty = on_empty,
    on_capped = on_capped
  )
  for (name in names(choices)) {
    value <- values[[name]]
    if (
      !is.character(value) || length(value) != 1 || !value %in% choices[[name]]
    ) {
      abort_samplyr(
        "{.arg {name}} must be one of {.val {choices[[name]]}}",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  }
  check_on_capped_applies(
    on_capped,
    method,
    n,
    custom_spec,
    plan_take = provides_take,
    call = call
  )
  validate_reserve(
    reserve,
    method,
    n,
    custom_spec = custom_spec,
    provides_take = provides_take,
    call = call
  )

  invisible(NULL)
}

#' Check a reserve against the method and the take
#'
#' The settlement weight drops the unit that stopped the list, so a take of 1
#' leaves 0 / 0. A take that comes from `frac`, an allocation or a plan is
#' known only at execution.
#' @noRd
validate_reserve <- function(
  reserve,
  method,
  n,
  custom_spec = NULL,
  provides_take = FALSE,
  call = caller_env()
) {
  if (is_null(reserve)) {
    return(invisible(NULL))
  }
  whole_pool <- is.numeric(reserve) &&
    length(reserve) == 1L &&
    identical(as.double(reserve), Inf)
  if (
    !whole_pool &&
      (!is.numeric(reserve) ||
        length(reserve) != 1L ||
        !is_integerish_numeric(reserve) ||
        reserve < 1 ||
        reserve > .Machine$integer.max)
  ) {
    abort_samplyr(
      c(
        "{.arg reserve} must be a single whole number of at least 1, or
         {.code Inf} to list every unit of the pool.",
        "x" = if (
          is.numeric(reserve) &&
            length(reserve) == 1L &&
            !is.na(reserve) &&
            reserve > .Machine$integer.max
        ) {
          "{.arg reserve} is above the largest integer R stores."
        }
      ),
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }
  if (!is_null(custom_spec) || !method %in% c("srswor", "systematic")) {
    abort_samplyr(
      c(
        "A {.arg reserve} needs {.code method = \"srswor\"} or
         {.code \"systematic\"}.",
        "x" = "The stage draws with {.val {method}}."
      ),
      call = call,
      class = "samplyr_error_reserve_method"
    )
  }
  if (provides_take || is_null(n)) {
    return(invisible(NULL))
  }
  takes <- if (is.data.frame(n)) n$n else n
  if (any(takes < 2)) {
    abort_samplyr(
      c(
        "A {.arg reserve} needs a take of at least 2 in every pool.",
        "x" = "{.arg n} sets a take of {.val {min(takes)}}.",
        "i" = "With a take of 1, a list that stops at its first unit
               leaves the settlement weight at 0 / 0."
      ),
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }
  invisible(NULL)
}

#' Refuse a strict shortfall policy where no fixed take can fall short
#'
#' Only a fixed number of units drawn without replacement can exceed a pool.
#' A random-size method has an expected size, a with-replacement method can
#' take more units than a pool holds, and a rate never exceeds one, so
#' `on_capped = "error"` would never act there.
#' @noRd
check_on_capped_applies <- function(
  on_capped,
  method,
  n,
  custom_spec,
  plan_take = FALSE,
  call = caller_env()
) {
  if (!identical(on_capped, "error")) {
    return(invisible(NULL))
  }
  kind <- list(
    method = method,
    method_type = custom_spec$type,
    method_fixed = custom_spec$fixed_size
  )
  reason <- if (is_random_size_method(kind)) {
    "{.val {method}} draws a random number of units, so it has no fixed
     take to fall short of."
  } else if (is_multi_hit_method(kind)) {
    "{.val {method}} draws with replacement, so a take can exceed the
     units a pool holds."
  } else if (plan_take) {
    "{.arg n} is a certainty plan, which sets each PSU's take itself, so
     the stage has no take of its own to check."
  } else if (is_null(n)) {
    "{.arg frac} gives a rate, which never exceeds a pool."
  }
  if (is_null(reason)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.code on_capped = \"error\"} applies to a fixed take {.arg n}
       drawn without replacement.",
      "x" = reason
    ),
    call = call,
    class = "samplyr_error_draw_argument"
  )
}

#' @noRd
validate_draw_args <- function(
  n,
  frac,
  method,
  mos,
  has_alloc,
  n_is_df,
  frac_is_df,
  strata_vars = NULL,
  aux = NULL,
  bounds = NULL,
  spread = NULL,
  custom_spec = NULL,
  warn_ignored = TRUE,
  provides_take = FALSE,
  alloc = NULL,
  call = rlang::caller_env()
) {
  if (has_alloc && is_null(n) && !is_null(frac)) {
    abort_samplyr(
      c(
        "{.arg frac} cannot be combined with {.arg alloc} in {.fn stratify_by}.",
        "i" = "Use {.arg n} with allocation methods, or remove {.arg alloc} and keep {.arg frac}."
      ),
      class = "samplyr_error_alloc_frac_with_alloc",
      call = call
    )
  }

  # A name makes even a single value a stratum's size.
  per_stratum <- n_is_df || !is_null(names(n))
  if (has_alloc && !is_null(n) && per_stratum) {
    sizes <- if (n_is_df) n$n else n
    method_txt <- if (is_null(alloc)) {
      "the allocation method"
    } else {
      cli::format_inline("{.code alloc = \"{alloc}\"}")
    }
    total_hint <- if (is_integerish_numeric(sizes)) {
      cli::format_inline(", such as their total {.code n = {sum(sizes)}}")
    } else {
      ""
    }
    abort_samplyr(
      c(
        "Per-stratum {.arg n} cannot be combined with {.arg alloc} in {.fn stratify_by}.",
        "x" = "{.arg n} is a {if (n_is_df) 'table' else 'named vector'} of
               stratum sizes, while {method_txt} computes those sizes from a
               single total. One of the two would be ignored.",
        "i" = "To draw these sizes, remove {.arg alloc} from {.fn stratify_by}.",
        "i" = "To let {method_txt} split a total, pass one number{total_hint}."
      ),
      class = "samplyr_error_alloc_named_n_with_alloc",
      call = call
    )
  }

  is_balanced <- method %in%
    c(balanced_methods, balanced_wr_methods) ||
    (!is_null(custom_spec) && is_balanced_type(custom_spec$type))
  is_pps <- method %in%
    pps_methods ||
    (!is_null(custom_spec) && !is_balanced_type(custom_spec$type))

  if (is_pps && is_null(mos)) {
    abort_samplyr(
      "PPS methods require {.arg mos} (measure of size)",
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  if (warn_ignored && !is_pps && !is_balanced && !is_null(mos)) {
    warn_samplyr(
      "{.arg mos} is ignored for non-PPS methods",
      call = call,
      class = "samplyr_warning_draw_argument_ignored"
    )
  }

  if (!is_null(aux) && !is_balanced) {
    abort_samplyr(
      c(
        "{.arg aux} is only supported for balanced sampling
         ({.val cube} or a custom method registered with
         {.code type = \"balanced_wor\"}).",
        "x" = "Current method: {.val {method}}"
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  if (!is_null(aux)) {
    if (!is.character(aux) || length(aux) < 1) {
      abort_samplyr(
        "{.arg aux} must specify at least one column name",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  }

  if (
    !is_null(aux) &&
      !is_null(custom_spec) &&
      is_balanced_type(custom_spec$type) &&
      !isTRUE(custom_spec$supports_aux)
  ) {
    abort_samplyr(
      "Method {.val {method}} does not support ordinary auxiliary balancing variables.",
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  if (!is_null(bounds) && !identical(method, "cube")) {
    abort_samplyr(
      c(
        "{.fn bound} constraints are only supported by {.code method = \"cube\"}.",
        "x" = "Current method: {.val {method}}"
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  supports_spread <- method %in%
    spatial_balanced_methods ||
    (!is_null(custom_spec) &&
      is_balanced_type(custom_spec$type) &&
      isTRUE(custom_spec$supports_spread))
  if (!is_null(spread) && !supports_spread) {
    abort_samplyr(
      c(
        "{.arg spread} requires a spatially balanced method.",
        "i" = "Use {.code method = \"lpm2\"} or {.code method = \"scps\"}.",
        "i" = "Registered balanced methods may opt in with {.code supports_spread = TRUE}.",
        "x" = "Current method: {.val {method}}"
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }
  if (supports_spread && is_null(spread)) {
    hint <- if (!is_null(custom_spec)) {
      c(
        "i" = "To draw without coordinates, register the function again under another name, without {.code supports_spread = TRUE}."
      )
    }
    abort_samplyr(
      c("Method {.val {method}} requires {.arg spread} coordinates.", hint),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }
  if (
    method %in% spatial_balanced_methods && (!is_null(aux) || !is_null(bounds))
  ) {
    abort_samplyr(
      "Method {.val {method}} cannot combine {.arg spread} with cube auxiliary or count-bound constraints.",
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  is_random_size <- method %in%
    rs_poisson_methods ||
    (!is_null(custom_spec) && !custom_spec$fixed_size)
  if (is_random_size) {
    if (!is_null(n) && !is_null(frac)) {
      abort_samplyr(
        "Specify either {.arg n} (expected sample size) or {.arg frac}, not both",
        class = "samplyr_error_alloc_size_conflict",
        call = call
      )
    }
    if (is_null(n) && is_null(frac)) {
      abort_samplyr(
        "{.val {method}} sampling requires {.arg n} or {.arg frac}",
        class = "samplyr_error_alloc_size_absent",
        call = call
      )
    }
  } else if (method == "pps_cps") {
    if (!is_null(frac)) {
      abort_samplyr(
        "{.val pps_cps} sampling requires {.arg n}, not {.arg frac}",
        class = "samplyr_error_alloc_size_conflict",
        call = call
      )
    }
    if (is_null(n)) {
      abort_samplyr(
        "{.val pps_cps} sampling requires {.arg n}",
        class = "samplyr_error_alloc_size_absent",
        call = call
      )
    }
  } else {
    if (is_null(n) && is_null(frac) && !provides_take) {
      abort_samplyr(
        "Specify either {.arg n} or {.arg frac}",
        class = "samplyr_error_alloc_size_absent",
        call = call
      )
    }
    if (!is_null(n) && !is_null(frac)) {
      abort_samplyr(
        "Specify either {.arg n} or {.arg frac}, not both",
        class = "samplyr_error_alloc_size_conflict",
        call = call
      )
    }
  }

  if (!is_null(n) && !n_is_df) {
    if (!is.numeric(n)) {
      abort_samplyr(
        c(
          "{.arg n} must be numeric or a data frame",
          "i" = panel_size_hint(n)
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    finite <- check_take_all(n, method, custom_spec, has_alloc, call = call)
    if (
      (length(finite) > 0L || length(n) == 0L) && !is_finite_numeric(finite)
    ) {
      abort_samplyr(
        "{.arg n} must not contain NA, NaN or {.code -Inf}",
        class = "samplyr_error_alloc_n_non_finite",
        call = call
      )
    }
    if (!is_null(names(n)) && is_null(strata_vars)) {
      abort_samplyr(
        c(
          "Named {.arg n} requires stratification at this stage.",
          "i" = "Add {.fn stratify_by} before this {.fn draw} (per-stage; stage-1 strata do not carry over), or pass a scalar."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    check_allocation_names(n, "n", call = call)
    if (!is_null(names(n)) && length(strata_vars) > 1) {
      abort_samplyr(
        c(
          "Named {.arg n} vectors are only supported for single stratification variables.",
          "i" = "Use a data frame with columns {.val {strata_vars}} and {.val n}."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (length(n) > 1 && (is_null(names(n)) || is_null(strata_vars))) {
      abort_samplyr(
        "{.arg n} must be a scalar, a named vector, or a data frame",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (any(n <= 0)) {
      abort_samplyr(
        c(
          "{.arg n} must be positive",
          if (!is_null(names(n))) take_none_hint("n", n)
        ),
        class = "samplyr_error_alloc_n_bounds",
        call = call
      )
    }
    check_n_integer(finite, method, custom_spec, has_alloc, call = call)
  }

  if (!is_null(frac) && !frac_is_df) {
    if (!is.numeric(frac)) {
      abort_samplyr(
        "{.arg frac} must be numeric or a data frame",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (!is_finite_numeric(frac)) {
      abort_samplyr(
        "{.arg frac} must not contain NA, NaN, or Inf",
        class = "samplyr_error_alloc_frac_non_finite",
        call = call
      )
    }
    if (!is_null(names(frac)) && is_null(strata_vars)) {
      abort_samplyr(
        c(
          "Named {.arg frac} requires stratification at this stage.",
          "i" = "Add {.fn stratify_by} before this {.fn draw} (per-stage; stage-1 strata do not carry over), or pass a scalar."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (length(frac) > 1 && is_null(names(frac))) {
      abort_samplyr(
        "{.arg frac} must be a scalar, a named vector, or a data frame",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    check_allocation_names(frac, "frac", call = call)
    if (!is_null(names(frac)) && length(strata_vars) > 1) {
      abort_samplyr(
        c(
          "Named {.arg frac} vectors are only supported for single stratification variables.",
          "i" = "Use a data frame with columns {.val {strata_vars}} and {.val frac}."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (any(frac <= 0)) {
      abort_samplyr(
        c(
          "{.arg frac} must be positive",
          if (!is_null(names(frac))) take_none_hint("frac", frac)
        ),
        class = "samplyr_error_alloc_frac_bounds",
        call = call
      )
    }
    # Prefer custom type over built-in name classification.
    is_wor <- if (!is_null(custom_spec)) {
      custom_spec$type %in% c("wor", "balanced_wor")
    } else {
      !(method %in% multi_hit_methods)
    }
    if (is_wor && any(frac > 1)) {
      abort_samplyr(
        "{.arg frac} cannot exceed 1 for without-replacement methods",
        class = "samplyr_error_alloc_frac_wor_bounds",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' @noRd
validate_bounds <- function(
  min_n,
  max_n,
  has_alloc,
  has_frac = FALSE,
  warn_ignored = TRUE,
  call = rlang::caller_env()
) {
  if (!is_null(min_n)) {
    if (!is.numeric(min_n) || length(min_n) != 1 || !is_finite_numeric(min_n)) {
      abort_samplyr(
        "{.arg min_n} must be a single positive integer",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    if (
      min_n < 1 || !is_integerish_numeric(min_n) || min_n > .Machine$integer.max
    ) {
      abort_samplyr(
        "{.arg min_n} must be a positive integer",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    if (warn_ignored && !has_alloc && !has_frac) {
      warn_samplyr(
        "{.arg min_n} applies only with {.arg frac} or with an allocation method in {.fn stratify_by}",
        class = "samplyr_warning_draw_argument_ignored"
      )
    }
  }

  if (!is_null(max_n)) {
    if (!is.numeric(max_n) || length(max_n) != 1 || !is_finite_numeric(max_n)) {
      abort_samplyr(
        "{.arg max_n} must be a single positive integer",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    if (
      max_n < 1 || !is_integerish_numeric(max_n) || max_n > .Machine$integer.max
    ) {
      abort_samplyr(
        "{.arg max_n} must be a positive integer",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    if (warn_ignored && !has_alloc && !has_frac) {
      warn_samplyr(
        "{.arg max_n} applies only with {.arg frac} or with an allocation method in {.fn stratify_by}",
        class = "samplyr_warning_draw_argument_ignored"
      )
    }
  }

  if (!is_null(min_n) && !is_null(max_n) && min_n > max_n) {
    abort_samplyr(
      "{.arg min_n} ({min_n}) cannot be greater than {.arg max_n} ({max_n})",
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }
  invisible(NULL)
}

#' @noRd
validate_certainty <- function(
  certainty_size,
  certainty_prop,
  mos,
  method,
  strata_vars,
  certainty_size_is_df,
  certainty_prop_is_df,
  custom_spec = NULL,
  call = rlang::caller_env()
) {
  if (!is_null(certainty_size) && !is_null(certainty_prop)) {
    abort_samplyr(
      "Specify only one of {.arg certainty_size} or {.arg certainty_prop}, not both.",
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }

  has_certainty <- !is_null(certainty_size) || !is_null(certainty_prop)
  if (!has_certainty) {
    return(invisible(NULL))
  }

  if (is_null(mos)) {
    abort_samplyr(
      "Certainty selection requires {.arg mos} to be specified.",
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  # A unit that can be hit more than once is taken once instead.
  is_pps <- method %in%
    c(pps_wor_methods, pps_wr_methods) ||
    (!is_null(custom_spec) && custom_spec$type %in% c("wor", "wr"))
  if (!is_pps) {
    abort_samplyr(
      c(
        "Certainty selection is only available for PPS methods.",
        "i" = "Valid methods: {.val {c(pps_wor_methods, pps_wr_methods)}}",
        "i" = "Methods registered via {.fn sondage::register_method} with {.code type = \"wor\"} or {.code \"wr\"} are also supported.",
        "x" = "Current method: {.val {method}}"
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }

  if (certainty_size_is_df) {
    if (is_null(strata_vars)) {
      abort_samplyr(
        "Data frame for {.arg certainty_size} requires stratification. Use {.fn stratify_by} first.",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    validate_draw_df(certainty_size, strata_vars, "certainty_size", call = call)
    vals <- certainty_size$certainty_size
    if (!is_finite_numeric(vals) || any(vals <= 0)) {
      abort_samplyr(
        "{.arg certainty_size} values must be positive numbers.",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  } else if (!is_null(certainty_size)) {
    if (
      !is.numeric(certainty_size) ||
        length(certainty_size) != 1 ||
        !is_finite_numeric(certainty_size) ||
        certainty_size <= 0
    ) {
      abort_samplyr(
        "{.arg certainty_size} must be a single positive number or a data frame.",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  }

  if (certainty_prop_is_df) {
    if (is_null(strata_vars)) {
      abort_samplyr(
        "Data frame for {.arg certainty_prop} requires stratification. Use {.fn stratify_by} first.",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
    validate_draw_df(certainty_prop, strata_vars, "certainty_prop", call = call)
    vals <- certainty_prop$certainty_prop
    if (!is_finite_numeric(vals) || any(vals <= 0) || any(vals >= 1)) {
      abort_samplyr(
        "{.arg certainty_prop} values must be between 0 and 1 (exclusive).",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  } else if (!is_null(certainty_prop)) {
    if (
      !is.numeric(certainty_prop) ||
        length(certainty_prop) != 1 ||
        !is_finite_numeric(certainty_prop) ||
        certainty_prop <= 0 ||
        certainty_prop >= 1
    ) {
      abort_samplyr(
        "{.arg certainty_prop} must be a single number between 0 and 1 (exclusive) or a data frame.",
        call = call,
        class = "samplyr_error_draw_argument"
      )
    }
  }
  invisible(NULL)
}

#' @noRd
validate_prn <- function(
  prn,
  method,
  custom_spec = NULL,
  call = rlang::caller_env()
) {
  if (is_null(prn)) {
    return(invisible(NULL))
  }
  supports_prn <- method %in%
    prn_methods ||
    (!is_null(custom_spec) && custom_spec$supports_prn)
  if (!supports_prn) {
    abort_samplyr(
      c(
        "{.arg prn} is only supported for methods that use permanent random numbers.",
        "i" = "Valid methods: {.val {prn_methods}}",
        "i" = "Custom methods can declare PRN support via {.fn sondage::register_method}.",
        "x" = "Current method: {.val {method}}"
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }
  if (identical(method, "srswor") && !sondage_srs_takes_prn()) {
    abort_samplyr(
      c(
        "{.arg prn} with {.code method = \"srswor\"} needs a sondage that
         draws simple random samples on permanent random numbers.",
        "x" = "The installed sondage refuses them.",
        "i" = "Install a current sondage, or draw without {.arg prn}."
      ),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }
  invisible(NULL)
}

#' Whether the installed sondage draws SRSWOR on PRNs
#' @noRd
sondage_srs_takes_prn <- function() {
  spec <- tryCatch(
    sondage::method_spec("srs", dispatcher = "equal_prob_wor"),
    error = function(e) NULL
  )
  isTRUE(spec$supports_prn)
}

#' The hint for a stratum meant to take no units, as in cut-off sampling
#'
#' With `values`, the hint is given only when one of them is zero. Without,
#' it is the form for a stratum the allocation leaves out.
#' @noRd
take_none_hint <- function(arg, values = NULL) {
  if (is_null(values)) {
    return(c(
      "i" = "If a stratum takes no units on purpose, such as the take-none
             class of a cut-off design, filter its units out of the frame."
    ))
  }
  if (!any(values == 0)) {
    return(NULL)
  }
  c(
    "i" = paste0(
      "To leave out a stratum that takes no units, such as the take-none ",
      "class of a cut-off design, filter its units out of the frame and ",
      "drop it from {.arg ",
      arg,
      "}."
    )
  )
}

#' Refuse a plan's per-stratum takes at a stage with no strata
#'
#' Names the stratification of the nearest earlier stage, which is the one a
#' multistage allocation is keyed on.
#' @noRd
abort_plan_unstratified <- function(design, stage, call = caller_env()) {
  earlier <- Filter(
    Negate(is_null),
    lapply(design$stages[seq_len(stage - 1L)], function(s) s$strata$vars)
  )
  vars <- if (length(earlier)) earlier[[length(earlier)]]
  abort_samplyr(
    c(
      "This svyplan plan gives a sample size for each of its strata, and
       stage {stage} has no strata to match them to.",
      "i" = if (length(vars)) {
        "Repeat the stratification at this stage,
         {.code {paste0('stratify_by(', paste(vars, collapse = ', '), ')')}},
         before {.fn draw}. Strata do not carry over from one stage to the
         next."
      } else {
        "Add {.fn stratify_by} with the plan's strata before {.fn draw}."
      }
    ),
    class = "samplyr_error_alloc_invalid_input_type",
    call = call
  )
}
