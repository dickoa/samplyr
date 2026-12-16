#' Selection methods
#'
#' The eighteen built-in selection methods, the inputs that each one requires,
#' and the names of registered methods. The `method` argument of [draw()]
#' selects one of them.
#'
#' The built-in methods form three families: equal probability, PPS
#' (probability proportional to size, which requires `mos`), and balanced.
#'
#' | Method              | Replacement | Size   | `mos`    | Also accepts    |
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
#' Every method is drawn with `n` or `frac`, except `pps_cps`, which requires
#' `n`. For a fixed-size method, `round` controls how [draw()] converts `frac`
#' to an integer sample size (up by default), and `bernoulli` and `pps_poisson`
#' use the unrounded expected size. `prn` is always optional. `aux` is optional
#' for `cube` and `cube_wr`, and `spread` is required for `lpm2` and `scps`.
#'
#' # What each method does
#'
#' - `srswor`, the default: simple random sampling without replacement.
#' - `srswr`: simple random sampling with replacement, so a unit can be
#'   drawn more than once.
#' - `systematic`: selection at a fixed interval from a random start.
#' - `bernoulli`: an independent trial for each unit, with equal
#'   probabilities.
#' - `pps_systematic`: systematic PPS, with exact inclusion probabilities. The
#'   selection depends on the frame order, so with a frame sorted by `control`,
#'   the sample is spread across the sorted order.
#' - `pps_brewer`: Brewer's method for any sample size, with exact
#'   inclusion probabilities. The joint probabilities are exact with two
#'   draws per stratum or in a stratum small enough to enumerate, and
#'   approximate otherwise. `PPS_BREWER` in SAS and SPSS selects two units
#'   per stratum.
#' - `pps_cps`: conditional Poisson sampling, the design of maximum entropy,
#'   with exact joint probabilities.
#' - `pps_sampford`: Sampford's method, with exact joint probabilities. It is
#'   the `PPS_SAMPFORD` method of SAS and SPSS.
#' - `pps_poisson`: Poisson sampling, the PPS form of `bernoulli`.
#' - `pps_sps` (sequential Poisson) and `pps_pareto`: order sampling, whose
#'   inclusion probabilities reach their targets only approximately.
#' - `pps_multinomial`: PPS with replacement, with any number of hits per
#'   unit and the Hansen-Hurwitz estimator.
#' - `pps_chromy`: Chromy's sequential method, which depends on the frame
#'   order. It is the `PPS_SEQ` method of SAS.
#' - `pps_systematic_mr`: systematic PPS without the limit of one hit per
#'   unit, the `PPS_SYS` method of SAS. Under `pps_systematic`, the
#'   inclusion probability of a large unit is limited to 1 and the unit is
#'   selected once. Under `pps_systematic_mr`, the unit receives one hit for
#'   each sampling interval that its size covers.
#' - `cube`: the cube method of Deville and \enc{Tillé}{Tille} (2004). The
#'   sample is balanced on `aux`, so that the Horvitz-Thompson estimates of the
#'   auxiliary totals equal or nearly equal the population totals, with equal or
#'   unequal (`mos`) inclusion probabilities. In a stratified draw, the
#'   stratified cube algorithm is used (Chauvet 2009). `"balanced"` is an alias
#'   of `"cube"`. At most two stages of a design can use a balanced method.
#' - `cube_wr`: the cube method with replacement of Rubin and Chauvet
#'   (2026), for a sample balanced on `aux` in which a unit can receive
#'   several hits. Each unit receives the integer part of its expected hits
#'   deterministically, and the hits beyond it are balanced. A unit can
#'   receive more than one hit beyond the integer part, so the method is not
#'   of minimum replacement. Each stratum is drawn separately. The stages
#'   below a `cube_wr` stage must select every unit (`draw(frac = 1)`), and
#'   `spread`, `prn`, count bounds and certainty rules are not accepted.
#' - `lpm2` and `scps`: spatially balanced sampling on the `spread`
#'   coordinates.
#'
#' Minimum replacement, in the Replacement column, gives each unit either
#' `floor(E)` or `ceiling(E)` hits, where `E` is its expected number of
#' hits, so a unit never receives more hits than its size implies. When
#' every `E` is below 1, `pps_systematic_mr` selects the same units as
#' `pps_systematic` with the same seed.
#'
#' # Choosing a PPS method
#'
#' When a protocol names the method, use that method.
#'
#' Otherwise, a general fixed-size method is the usual choice. With
#' `pps_brewer`, `pps_cps` and `pps_sampford`, any number of units can be
#' selected and the selection does not depend on the frame order. In a pool with
#' at least two units drawn outside certainty, every pair of units with positive
#' inclusion probabilities has a positive joint probability, so the variance can
#' be estimated from the design.
#'
#' `pps_systematic`, `pps_systematic_mr` and `pps_chromy` depend on the frame
#' order. With a frame sorted by `control`, the sample is spread across the
#' sorted order, which is why many household survey protocols use them. Under
#' the two systematic methods, some pairs of units can have a joint probability
#' of zero, for which no design-unbiased variance estimator exists, and the
#' standard errors can be far too small when the frame order has a period equal
#' to the sampling interval. [as_svydesign()] uses Brewer's approximation for a
#' `pps_systematic` stage and reads a `pps_systematic_mr` or `pps_chromy` stage
#' as drawn with replacement, as [variance_estimation] describes.
#'
#' [draw()] accepts permanent random numbers (`prn`) with `pps_poisson`,
#' `pps_sps` and `pps_pareto`, for samples coordinated across occasions or
#' surveys. In small
#' pools, the inclusion probabilities of order sampling depart from the
#' targets, less for `pps_pareto` than for `pps_sps`. An estimator built on
#' the targets can be biased by these departures, by an amount that depends on
#' the study variable, so check it on the variables of the survey. For
#' coordinated samples from small pools, prefer `pps_pareto`.
#'
#' # Spreading the sample
#'
#' A sample can be spread over the areas of a frame in four ways, each with
#' a different cost.
#' - `control` with `pps_systematic`, `pps_systematic_mr` or `pps_chromy`:
#'   an implicit stratification, with the variance limits given above.
#' - Finer strata in [stratify_by()], down to two sampled units per stratum,
#'   with a general method: every joint probability remains positive, with more
#'   strata and smaller sample sizes in each.
#' - `method = "cube"` with `aux = c(bound(province))`: the count in each
#'   province is fixed to an integer adjacent to its expected count.
#' - `method = "lpm2"` or `"scps"` with `spread`: a spatially balanced
#'   sample.
#'
#' Bounded `cube`, `lpm2` and `scps` keep exact inclusion probabilities, but
#' have no joint probabilities and no linearization. To estimate their variance,
#' use the generalized replicates, the generic `"subbootstrap"`, or
#' `"mrbbootstrap"` when no size is given ([variance_estimation]). No method is
#' best for every analysis.
#'
#' # Inclusion probabilities and inference
#'
#' A sample can be drawn with a method that has no exact variance estimator.
#' [variance_estimation] gives the variance estimator of each method and how
#' exact it is. The targets of SPS, Pareto and registered methods with
#' approximate probabilities require `allow_approximate = TRUE` in
#' [exante_expectation()] and [exante_overlaps()], and estimates built on them
#' are not design-unbiased in general. These functions stop with an error for a
#' method with unknown probabilities.
#'
#' # Fixed and random sample size
#'
#' For a method of fixed size, `n` is the realized sample size. For `bernoulli`
#' and `pps_poisson`, `n` is the expected size. [draw()] converts it to `frac =
#' n / N`, with `N` the size of the stratum or frame, and the realized size
#' varies around it.
#'
#' For `pps_poisson`, the inclusion probabilities are
#' `pi_i = min(f * x_i / mean(x), 1)`, where `f` is `frac` and `x_i` the
#' measure of size. The excess of a probability limited to 1 is not given
#' to the other units, so the expected sample size can be below `f * N`
#' when large units dominate the measure of size, and `frac = 1` selects
#' every unit only when the measure of size is constant. Declare such units
#' with `certainty_size` or `certainty_prop`. The probabilities of the
#' remaining units are then computed again on the reduced target and the
#' reduced total of the measure of size. [draw()] gives the rule for `n`
#' and `frac` with certainty units.
#'
#' [execute()] warns once per stage when the expected size of a pool falls
#' more than 5% below what the pool could reach, and gives the pools and
#' the number of probabilities limited to 1. The Horvitz-Thompson
#' estimates remain unbiased, because the weights are the inverses of the
#' probabilities used in the draw.
#'
#' With an allocation in [stratify_by()] (`equal`, `proportional`, `neyman`,
#' `optimal`, `power`), give the total sample size with `n`. `alloc` cannot
#' be combined with `frac`.
#'
#' # Registered methods
#'
#' A method registered with [sondage::register_method()] is named `"pps_<name>"`
#' for `type = "wor"` or `type = "wr"`, and `"balanced_<name>"` for `type =
#' "balanced_wor"`, for which `mos` is optional. sondage also accepts `type =
#' "balanced"` for that type. With `supports_aux = TRUE`, balancing variables
#' are accepted in `aux`, and with `supports_spread = TRUE`, coordinates are
#' required in `spread`. To draw such a method without coordinates, register it
#' again under another name, without `supports_spread = TRUE`. A method that
#' declares both is drawn with `aux` and `spread` together, for a sample that is
#' balanced and spread. Under [stratify_by()], a method that declares
#' `supports_strata = TRUE` is called once for all strata, as `"cube"` is, and
#' any other registered method is called once per stratum.
#'
#' The weights are `1 / pik`, where `pik` is the vector passed to the
#' method: the target inclusion probabilities, or the expected hits for
#' `type = "wr"`. A selected unit with `pik` equal to zero has no weight,
#' and [execute()] stops with an error. The `probabilities` tier declared at
#' registration must be `"exact"` or `"approximate"`, because the weights
#' of a method with `"unknown"` probabilities would be biased, so [draw()]
#' stops with an error for `"unknown"`. `sample(prob = pik)` without
#' replacement is such a method: its inclusion probabilities are not `pik`.
#' With replacement, its expected hits are `pik`, so it is a valid
#' `type = "wr"` method.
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
#'   [variance_estimation] for the variance estimator of each method,
#'   [joint_expectation()] for the methods with exact joint quantities.
#'
#' In the book *Survey Sampling Design with R*:
#' - [Selection methods](https://www.ahmadoudicko.com/sampling-design-r-book/chapters/appendix-c-methods.html), for a comparison of
#'   the methods.
#' - [Custom selection methods](https://www.ahmadoudicko.com/sampling-design-r-book/chapters/appendix-d-custom-methods.html), for a
#'   registration with its variance family.
NULL

#' Specify how units are selected
#'
#' @description
#' `draw()` sets the sample size or sampling fraction and the selection method
#' for the current stage, with the inputs required by the method: a measure of
#' size for PPS, balancing variables for the cube method, coordinates for the
#' spatial methods. It completes the stage. Use [add_stage()] to specify the
#' next stage, or [execute()] to select units from a frame.
#'
#' A selection pool is the set of units eligible for selection at a stage within
#' one stratum and one selection of the parent unit. Stage 1 has one pool per
#' stratum, or one pool if it is unstratified. At a later stage, each selection
#' of a parent unit has one pool per stratum, so a parent unit selected twice
#' above a stage stratified by sex has four pools.
#'
#' @param .data A `sampling_design` object from [sampling_design()],
#'   [add_stage()], [stratify_by()] or [cluster_by()].
#' @param n Sample size. A single value applies to the whole stage if it is
#'   unstratified and to each stratum if it is stratified. With
#'   `stratify_by(alloc = )`, it is the total allocated across strata. At a
#'   later stage, these rules apply within each selected parent unit. For a
#'   random-size method, `n` is the target expected sample size, converted to
#'   `frac = n / N`. Other forms:
#'   - A named vector of sample sizes by stratum, for a single stratification
#'     variable: `draw(n = c(small = 20, large = Inf))`.
#'   - A data frame with every stratification column and an `n` column. For a
#'     sample size per parent unit, stratify the stage by the parent identifier:
#'     `add_stage() |> stratify_by(ea_id) |> draw(n = sizes)`. Rows for parent
#'     units that were not selected are not checked, so a mistyped identifier is
#'     not detected.
#'   - A size or plan object from svyplan ("Sizes from svyplan").
#'
#'   Stratum values are matched as `as.character()` writes them. When you supply
#'   sizes as a named vector or a data frame, omit `alloc`.
#'
#'   With a size of `Inf`, [execute()] selects every unit of the stratum in the
#'   frame it receives, with inclusion probability 1, so the stratum is
#'   enumerated in full whenever [execute()] runs the design. The measure of
#'   size has no effect on selection in that stratum, but is still checked (see
#'   `mos`). `Inf` is not accepted for a whole stage or for a method that can
#'   select a unit more than once. To select every unit of a stage, use
#'   `draw(frac = 1, method = "srswor")` without `mos`.
#'
#'   `n` must be a whole number for a fixed-size method or an allocation method.
#'   With a random-size method and no allocation method, `n` can be fractional
#'   ([selection_methods]).
#' @param frac Sampling fraction: a single value, a named vector by stratum, or
#'   a data frame with every stratification column and a `frac` column. Give `n`
#'   or `frac`, not both.
#' @param ... Must be empty. Arguments after `...` must be named in full.
#' @param min_n,max_n Minimum and maximum sample size per pool. `NULL` (no
#'   bound) by default.
#'   - With `frac`, each pool is bounded separately after rounding, with no
#'     fixed total, as `MINSIZE` and `MAXSIZE` in SPSS CSPLAN and `NMIN=` and
#'     `NMAX=` in SAS SURVEYSELECT. For a random-size method, the bounds apply
#'     to the target expected sample size.
#'   - With an allocation method, the sample size moved by a bound is
#'     reallocated over the other strata ("Population bounds and redistribution"
#'     in [stratify_by()]).
#'   - With `n` and no allocation method, the bounds are ignored with a warning.
#'
#'   Each nonempty stratum must receive at least one unit from the allocation,
#'   and `min_n = 1` ensures it. `min_n` includes the certainty units, so fewer
#'   than `min_n` units of a stratum can be drawn outside certainty. If `min_n`
#'   exceeds the population of a stratum and the method is without replacement,
#'   every unit of the stratum is selected. For bounds that differ by stratum,
#'   pass the sample sizes as a named `n` or a data frame.
#'   `frame_summary(design, frame, detail = "pool")` reports the sample size of
#'   each pool before selection.
#' @param reserve Number of reserve units to select in each pool in addition to
#'   the main sample: a whole number of at least 1, `Inf` for every unit of the
#'   pool, or `NULL` (no reserve, the default). For each pool, [execute()]
#'   selects the main sample and `reserve` additional units in random order.
#'   `.reserve_k` gives the release rank of each unit: 0 for the main sample,
#'   then 1, 2, ... for the reserve units in the order they are released. The
#'   rows of the sample are not sorted by this rank. `n` and `frac` still define
#'   the main sample only. If a pool contains fewer units than the main sample
#'   plus the reserve, all units in the pool are returned.
#'
#'   `reserve` requires `method = "srswor"` or `"systematic"`. An `n` below 2 is
#'   not accepted with it. A size from `frac`, an allocation or a plan must be
#'   at least 2 in every pool, unless it selects the whole pool, and
#'   [validate_frame()] and [execute()] check this before selection. The sample
#'   can be exported only after [execute()] finalizes it with the fieldwork
#'   outcomes ([reserve_lists]).
#' @param method Selection method, `"srswor"` by default. The eighteen built-in
#'   methods and their requirements are listed in [selection_methods]. A method
#'   registered with [sondage::register_method()] is named `"pps_<name>"` or
#'   `"balanced_<name>"`, and its `probabilities` tier must be `"exact"` or
#'   `"approximate"` ("Registered methods" in [selection_methods]).
#' @param mos Measure of size, a bare column name. Required for the PPS methods.
#'   Optional for `cube`, `cube_wr`, `lpm2`, `scps` and registered `balanced_`
#'   methods. Without `mos`, equal inclusion probabilities are used, or equal
#'   expected numbers of hits for `cube_wr`. A unit of size zero is not selected
#'   in a stratum drawn by size, and [execute()] warns. The column must exist
#'   and must not contain negative or infinite values, even in a stratum with `n
#'   = Inf`, where sizes can be zero, missing, or differ between the rows of a
#'   cluster.
#'
#'   A column name stored in a variable is written `.data[[v]]`, here and in
#'   `prn`, `aux` and `spread`, including inside `c()`: `aux = c(.data[[v1]],
#'   .data[[v2]])`.
#' @param prn Permanent random numbers for sample coordination (Ohlsson 1995): a
#'   bare numeric column with values strictly between 0 and 1 and no missing
#'   value. Accepted with `"srswor"`, `"bernoulli"`, `"pps_poisson"`,
#'   `"pps_sps"`, `"pps_pareto"` and `"scps"`. The sample is then determined by
#'   the PRN values, so samples drawn on the same PRNs are positively
#'   coordinated, and `seed` has no effect on the selection. Under `"srswor"`,
#'   the units with the smallest PRNs are selected in each pool.
#'
#'   Use independent PRNs for random selections at different stages. A unit
#'   selected with certainty at either stage does not depend on its PRN. Before
#'   selection, [execute()] stops with an error if a candidate row has the PRN
#'   value on which its unit was selected at a stage above, even if that value
#'   would leave the row outside the sample. A different column or value does
#'   not by itself make two stages independent. See `vignette("design-semantics")` for the rules of
#'   each method, the further exemptions of this check, and the update of the
#'   PRNs for negative coordination, which reduces the overlap of two samples.
#' @param aux Balancing variables for `method = "cube"`, `"cube_wr"`, or a
#'   balanced method registered with `supports_aux = TRUE`. Bare numeric
#'   columns, as in `aux = c(income, pop_density)`, are balancing variables: the
#'   Horvitz-Thompson estimates of their totals approximately equal the
#'   population totals. With `"cube"`, [bound()] declares bounds on the sample
#'   count of each category of a variable: `aux = c(income, bound(region))`.
#'   Under [cluster_by()], numeric values are summed to cluster level, and
#'   `bound()` variables must be constant within each cluster.
#' @param spread Spatial coordinates, required for `method = "lpm2"`, `"scps"`,
#'   and a balanced method registered with `supports_spread = TRUE`. Bare
#'   numeric columns, as in `spread = c(longitude, latitude)`, finite, with no
#'   missing value and on comparable scales. Under [cluster_by()], coordinates
#'   must be constant within each cluster.
#' @param round Rounding of `frac * N` to the sample size of a fixed-size
#'   method:
#'   - `"up"` (default): ceiling, the default of SAS SURVEYSELECT.
#'   - `"down"`: floor.
#'   - `"nearest"`: nearest integer, with halves rounded up, as SPSS CSPLAN
#'     rounds a rate.
#'
#'   After rounding, at least one unit is selected in each pool. A product
#'   within rounding error of an integer is treated as that integer. For a
#'   random-size method, the target expected sample size is `N * frac`, not
#'   rounded. An `n` given directly is not rounded either.
#' @param control <[`data-masking`][dplyr::dplyr_data_masking]> Variables by
#'   which the frame is ordered before selection:
#'   - one variable: `control = region`
#'   - nested variables: `control = c(region, district)`
#'   - serpentine order with [serp()]: `control = serp(region, district)`
#'   - descending order with [dplyr::desc()]: `control = c(region,
#'     desc(population))`
#'   - a combination: `control = c(region, serp(district, commune), desc(size))`
#'
#'   Character values are sorted by their bytes in UTF-8, as in the C locale, so
#'   the sample does not depend on the session locale. Missing values come last,
#'   even under `desc()`, and tied rows remain in frame order. See "Control
#'   sorting".
#' @param certainty_size,certainty_prop Thresholds for certainty selection with
#'   a PPS method. Give one of the two:
#'   - `certainty_size`: units with a measure of size at or above this value are
#'     selected with certainty. Equivalent to `CERTSIZE=` in SAS SURVEYSELECT.
#'   - `certainty_prop`: units whose share of the total size of the pool (`mos_i
#'     / sum(mos)`) is at or above this value, strictly between 0 and 1, are
#'     selected with certainty. The shares are computed again without the
#'     certainty units until no other unit reaches the threshold.
#'
#'   Each is a single value, or a data frame with the stratification columns and
#'   a column of the same name. A certainty unit is selected with probability 1,
#'   and once under a method that can select a unit more than once. The rest of
#'   the sample size is drawn from the other units.
#' @param certainty_overflow What happens when the number of certainty units of
#'   a pool exceeds its sample size:
#'   - `"error"` (default): [execute()] stops with an error.
#'   - `"allow"`: every unit of the pool is selected with stage weight 1,
#'     provided that every unit of the pool is a certainty unit.
#'
#'   If the certainty units reach or exceed the sample size of a pool that has
#'   other units, [execute()] stops with an error under either value, because
#'   the other units would have inclusion probability zero.
#' @param on_empty What happens when no unit is selected by a random-size method
#'   in a stratum or in the whole stage, or when a unit selected at the previous
#'   stage has no rows in the frame of this stage, such as a household with no
#'   eligible member:
#'   - `"error"` (default): stop with an error.
#'   - `"warn"`: warn and keep the empty selection.
#'   - `"silent"`: keep the empty selection without a message.
#'
#'   An empty selection is a valid outcome of a random-size design. It
#'   contributes zero to Horvitz-Thompson totals, which remain unbiased over
#'   repeated executions. `"warn"` and `"silent"` are intended for simulations
#'   and replicated executions, so check `nrow()` before analyzing a single
#'   sample. A unit that could not be listed or reached is nonresponse, not an
#'   empty unit, and is recorded with `response_status` ([units_not_fielded]).
#'   See [execution_conditions] for how an empty unit is recorded and exported.
#' @param on_capped What happens when a fixed sample size drawn without
#'   replacement exceeds the number of units of a pool, such as 12 households
#'   requested in an EA with 10 listed households:
#'   - `"warn"` (default): select every unit of the pool and warn. The inclusion
#'     probabilities are computed with this rule, so the weights remain valid.
#'   - `"error"`: stop before selection, and report the stage and the pools.
#'
#'   `"error"` requires `n` and a fixed-size method without replacement. See
#'   [execution_conditions] for the pools covered by the check.
#'
#' @return A `sampling_design` object with the stage completed, to pass to
#'   [add_stage()] or [execute()].
#'
#' @details
#' # Sizes from svyplan
#'
#' A size or plan object from svyplan is converted stage by stage, with the
#' coercions documented in svyplan. From an allocation of [svyplan::n_alloc()]
#' or [svyplan::n_alloc_joint()] that plans PSUs, `draw()` reads the number of
#' PSUs per stratum (`.n_1`) at stage 1 and the sample size per parent unit
#' (`.take_k`) at each later stage k, from the integer solution. These sizes
#' are given by stratum, and strata are declared stage by stage, so repeat the
#' `stratify_by()` of stage 1 at each later stage. A plan with a single size
#' cannot be used at a stage stratified without `alloc`. For a stage
#' stratified by several variables, the plan must contain those columns,
#' copied from the character and factor columns of the frame. A stratum marked
#' `take_all` in a one-stage allocation is given `n = Inf`.
#'
#' A precision object from a `prec_*()` function and an [svyplan::n_panel()]
#' plan are not sample sizes. For a panel, pass the number of units to select:
#' `ceiling(plan$n_issued)` for a fixed panel, and for a rotating panel the
#' `integer_issue` of each selection in the `selections` table of
#' [svyplan::design_schedule()], a number of PSUs when the schedule was built
#' with `take`. [rotation_program()] checks these numbers against the schedule.
#' The planning choices are described in `vignette("joint-allocation", package =
#' "svyplan")`.
#'
#' # Certainty-aware plans from svyplan
#'
#' For a certainty-aware [svyplan::n_alloc_joint()] plan built with a `psu`
#' register that has `psu_id`, pass the plan as `n` at stage 1 and again at the
#' stage where units are sampled within PSUs. At stage 1, use [cluster_by()] and
#' stratify by the stratum column of the plan. Units can be sampled within PSUs
#' at stage 2, or at a lower stage below stages with one unit selected per PSU,
#' such as `draw(n = 1)` of a segment per EA.
#'
#' At stage 1, [execute()] selects every certainty PSU and draws the remaining
#' number of PSUs in each stratum. With `n_psu_per_zone = 2`, two PSUs are drawn
#' per zone, and `.zone_1` identifies the zone, which is exported as a variance
#' stratum. With `n_psu_per_zone = 1`, one PSU is drawn per zone, and
#' `.variance_stratum_1` identifies the variance stratum formed by collapsing
#' zones ([variance_estimation]). The following requirements apply to such a
#' plan.
#'
#' - The method of stage 1 must be `pps_systematic`, `pps_brewer`, `pps_cps` or
#'   `pps_sampford`, with `mos` equal to the `N` of the register.
#' - The PSU identifiers of the frame are matched to `psu_id` by value, so both
#'   must be numbers or both labels. 64-bit integer identifiers (bit64) are
#'   matched exactly. See [write_design()] for the range stored in a design
#'   file.
#' - At the stage where units are sampled within PSUs, the method must be
#'   `srswor` or `systematic`, and an `alloc` method is required if the stage is
#'   stratified.
#' - `frac`, `certainty_size`, `certainty_prop`, `min_n`, `max_n`, and at stage
#'   1 `alloc`, cannot be combined with the plan.
#'
#' [svyplan::merge_psus()] merges the PSUs that are smaller than the sample size
#' per PSU.
#'
#' # Certainty selection
#'
#' In PPS sampling without replacement, the target inclusion probability `n *
#' mos_i / sum(mos)` of a large unit can exceed 1. Under certainty selection,
#' such units are given probability 1 and the rest of the sample is drawn from
#' the other units. The certainty units are marked in `.certainty_k`
#' ([sample_columns]). Certainty selection is available for the PPS methods
#' without replacement (`pps_systematic`, `pps_brewer`, `pps_cps`,
#' `pps_sampford`, `pps_poisson`, `pps_sps`, `pps_pareto`), for the methods that
#' can select a unit more than once (`pps_multinomial`, `pps_chromy`,
#' `pps_systematic_mr`), and for methods registered with `type = "wor"` or
#' `"wr"`.
#'
#' Without a certainty rule, the inclusion probabilities of a fixed-size method
#' are computed with `sondage::inclusion_prob()`. A unit whose share of the
#' total size of the pool is above `1 / n` is given probability 1, and the rest
#' of the sample size is spread over the other units, until no probability
#' exceeds 1. These units are selected with certainty, marked in `.certainty_k`,
#' counted in `n` and reported by [execute()]. Use `certainty_size` or
#' `certainty_prop` to declare the rule in the design instead. A unit whose
#' inclusion probability would be below 1 can also be selected with certainty by
#' a declared rule.
#'
#' A method that can select a unit more than once requires no rule. A large unit
#' can then be selected several times, with a separate subsample at the next
#' stage for each hit. With `certainty_size` or `certainty_prop`, such a unit is
#' selected once, with weight 1, and the remaining `n - n_c` hits are drawn from
#' the other units, where a unit can still be selected more than once. A
#' certainty PSU then has one subsample at the next stage. In the export, the
#' certainty units form a take-all stratum and the other hits are treated as
#' drawn with replacement. `pps_systematic_mr` with `certainty_size` corresponds
#' to `METHOD=PPS_SYS` with `CERTSIZE=` in SAS SURVEYSELECT, and
#' `pps_multinomial` to `METHOD=PPS_WR`.
#'
#' For `pps_poisson`, `n` or `frac` gives the target expected sample size,
#' certainty units included. The rest of the target is shared among the other
#' units in proportion to `mos`, and a probability above 1 is set to 1 without
#' redistributing the excess. The expected sample size after this step,
#' `n_expected` in [frame_summary()], can therefore be below the target
#' `n_target` ("Fixed and random sample size" in [selection_methods]).
#'
#' # Control sorting
#'
#' Use `control` to order the units before selection. For the systematic and
#' sequential methods (`systematic`, `pps_systematic`, `pps_systematic_mr`,
#' `pps_chromy`), sorting is a form of implicit stratification. Units are
#' selected at regular intervals along the sort order, of the cumulated
#' measure of size for the PPS methods, which can spread the sample over the
#' sorted variables. With the other methods, `control` is
#' accepted and the sort can change which units are selected for a given seed,
#' but the sample is not spread along it. With [stratify_by()], the frame is
#' sorted within each stratum.
#'
#' Nested sorting (`control = c(var1, var2)`) is in ascending order by each
#' variable in turn. In serpentine sorting ([serp()], Williams and Chromy 1980),
#' the direction alternates at each level, so units adjacent in the sorted frame
#' are also close in the hierarchy. See "Spreading the sample" in
#' [selection_methods] for a comparison of control sorting with the other ways
#' to spread a sample.
#'
#' @examples
#' ## Simple random sample of 100 EAs
#' srs <- sampling_design() |>
#'   draw(n = 100) |>
#'   execute(bfa_eas, seed = 1)
#' nrow(srs)
#' summary(srs$.weight)
#'
#' ## A size per stratum or a total allocated across strata
#' # The same total of 52 EAs, as 4 per region or allocated across the 13
#' # regions in proportion to their number of EAs.
#' per_region <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 4) |>
#'   execute(bfa_eas, seed = 12)
#' allocated <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 52) |>
#'   execute(bfa_eas, seed = 12)
#' table(per_region$region)
#' table(allocated$region)
#'
#' ## Sample sizes from a data frame
#' region_sizes <- data.frame(
#'   region = levels(bfa_eas$region),
#'   n = c(20, 12, 25, 18, 22, 16, 14, 15, 20, 18, 12, 10, 8)
#' )
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = region_sizes) |>
#'   execute(bfa_eas, seed = 123)
#'
#' ## PPS with certainty selection
#' # EAs with 800 households or more are selected with certainty, and the
#' # others with probability proportional to size.
#' sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 100, method = "pps_brewer", mos = households,
#'        certainty_size = 800) |>
#'   execute(bfa_eas, seed = 3)
#'
#' ## Systematic PPS on a sorted frame
#' # The EAs of each stratum are selected at regular intervals of the
#' # cumulated households, along the frame sorted by province and commune.
#' sampling_design() |>
#'   stratify_by(region, urban_rural) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 2, method = "pps_systematic", mos = households,
#'        control = c(province, commune)) |>
#'   execute(bfa_eas, seed = 7)
#'
#' ## Bernoulli sampling with an expected sample size
#' # n = 500 is converted to frac = 500 / N.
#' sampling_design() |>
#'   draw(n = 500, method = "bernoulli") |>
#'   execute(bfa_eas, seed = 42)
#'
#' ## Systematic PPS with minimum replacement
#' # The largest EA of Poura has more than an eighth of its households, so its
#' # expected number of hits is 1.74 out of 8, and it is selected once or
#' # twice, here twice. Each hit is a row, numbered by `.draw_1`, with weight
#' # 1 / 1.74.
#' poura <- subset(bfa_eas, commune == "Poura")
#' poura_sample <- sampling_design() |>
#'   draw(n = 8, method = "pps_systematic_mr", mos = households) |>
#'   execute(poura, seed = 1)
#' as.data.frame(poura_sample)[c("ea_id", "households", ".draw_1", ".weight")]
#'
#' @references
#' Ohlsson, E. (1995). Coordination of samples using permanent random
#' numbers. In Cox, B. G. et al. (eds.), *Business Survey Methods*, 153-169.
#' Wiley. \doi{10.1002/9781118150504.ch9}
#'
#' Williams, R. L. and Chromy, J. R. (1980). SAS sample selection MACROS.
#' *Proceedings of the Fifth Annual SAS Users Group International
#' Conference*, 392-396.
#'
#' @seealso
#' [sampling_design()] for the stage grammar, [stratify_by()] and
#' [cluster_by()] for the stage structure, [execute()] to select units,
#' [selection_methods] for the methods, [variance_estimation] for the variance
#' of each method.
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
    # An allocation is declared with the strata over which it divides the
    # sample size, and panels with the sample they partition.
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
        "The svyplan plan gives one sample size ({n}), and this stage is
         stratified by {.val {strata_vars}} without {.arg alloc}.",
        "x" = "Without {.arg alloc}, a single {.arg n} is the sample size of
               each stratum, so the planned size would be multiplied by the
               number of strata.",
        "i" = "Add {.arg alloc} to {.fn stratify_by} to allocate it across the
               strata, or plan per stratum with {.fn svyplan::n_alloc}.",
        "i" = "To select {n} units in each stratum, pass {.code n = {n}}."
      ),
      class = "samplyr_error_svyplan_total_per_stratum"
    )
  }
  if (from_plan && !is_null(names(n)) && is_null(strata_vars)) {
    abort_plan_unstratified(.data, current)
  }
  # A plan keys several strata only through the columns of its table.
  if (
    from_plan &&
      !is.data.frame(n) &&
      !is_null(names(n)) &&
      length(strata_vars) > 1L
  ) {
    problem <- svyplan_strata_key_problem(as.data.frame(plan), strata_vars)
    abort_samplyr(
      c(
        "The svyplan plan does not identify the strata of this stage, which is
         stratified by {.val {strata_vars}}.",
        "x" = if (!is_null(problem$missing)) {
          "The plan's table has no column {.val {problem$missing}}."
        } else {
          "Columns {.val {strata_vars}} of the plan's table do not distinguish
           its strata."
        },
        "i" = "Only the character and factor columns of the frame are copied
               into the plan. Convert an integer code, such as a region number,
               with {.fn factor} in the frame passed to svyplan.",
        "i" = "Or stratify by the single column used to build the plan, such as
               a combined {.code paste(region, urban_rural)}."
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
  # A count accepted as a whole number, such as (0.3 / 0.1) * 10, is stored
  # as one, so every method and allocation reads the same number.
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

#' Stop with an error for a reserve on more than one stage
#'
#' Finalization closes the lists of one stage. Version 1 finalizes one stage
#' per design, so a second reserve could not be finalized.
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
      "Only one stage of a design can have a {.arg reserve}.",
      "x" = "{.arg reserve} is set at stages {.val {labels}}."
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
#' forms accepted by every verb that takes columns. `NULL` for anything else,
#' which the caller rejects with its own message.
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
#' A string is rejected here, where the mistake is made, instead of failing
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
        "{.arg {arg}} must be a column name, not a string.",
        "i" = "Write {.code {arg} = {term}}, or {.code {arg} = .data[[v]]} when
               the column name is stored in a variable {.var v}."
      ),
      class = class %||% "samplyr_error_draw_string_column"
    )
  }
  abort_samplyr(
    c(
      "{.arg {arg}} must contain column names: bare names, or {.code
       .data[[v]]} for a name stored in a variable.",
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
#' reads `n` as its expected sample size, so 2.6 is a valid request. A
#' fixed-size method and an allocation method require whole units.
#' @noRd
n_is_expected_size <- function(method, custom_spec, has_alloc) {
  !has_alloc &&
    (method %in% rs_poisson_methods || identical(custom_spec$fixed_size, FALSE))
}

#' Whole counts stored as whole numbers
#'
#' A plain numeric vector, or the `n` column of a table, is rounded. The
#' values passed the integer check, so rounding changes them by less than the
#' tolerance. Anything else, such as a svyplan plan, is returned.
#' @noRd
round_whole_counts <- function(x) {
  if (is.data.frame(x) && is.double(x[["n"]])) {
    x[["n"]] <- round(x[["n"]])
  } else if (is.double(x) && !is.object(x)) {
    x[] <- round(x)
  }
  x
}

#' Stop with an error for a fractional `n` where whole units are required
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
      if (table || length(n) > 1L) {
        "The values of {.arg n} must be whole numbers."
      } else {
        "{.arg n} must be a whole number."
      },
      "i" = "{.arg n} can be fractional only for a random-size method without
             {.arg alloc}, where it is the target expected sample size."
    ),
    class = "samplyr_error_alloc_n_integer",
    call = call
  )
}

#' Take-all strata of a size table
#'
#' `Inf` in a named `n` or an `n` table selects every unit of that stratum in
#' the frame of the stage. It is rejected for an entire stage, for a total
#' divided by an allocation method, and for a method that can select a unit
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
        "i" = "{.code Inf} is accepted in a named {.arg n} or an {.arg n}
               table, where every unit of its stratum is selected.",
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
        "i" = "To select every unit of the stage, use {.code draw(frac = 1,
               method = \"srswor\")} without {.arg mos}."
      )
    )
  }
  if (has_alloc) {
    refuse(
      "With an allocation method, {.arg n} is the total to allocate and cannot
       be {.code Inf}."
    )
  }
  replacement <- if (is_null(custom_spec)) {
    builtin_traits[[method]]$replacement
  } else if (identical(canonical_method_type(custom_spec$type), "wr")) {
    "with"
  }
  if (identical(replacement, "with") || identical(replacement, "minimum")) {
    refuse(
      "{.code Inf} is not accepted with {.val {method}}, which can select a
       unit more than once.",
      c(
        "i" = "In a svyplan allocation, the {.code take_all} strata have {.code
               n = Inf}."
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
        "The data frame {.arg {value_col}} must contain every stratification
         variable.",
        "x" = "Missing column{?s}: {.val {missing_vars}}."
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
    message <- "The data frame {.arg {value_col}} must contain a {.val {value_col}} column."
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
        "The stratification columns of {.arg {value_col}} must not contain
         missing values.",
        "x" = "Columns with missing values: {.val {missing_key_cols}}."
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
      message <- "The data frame {.arg {value_col}} must have one row per stratum."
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
    # When every stratum is take-all, no finite value is left to check.
    whole_only <- value_col == "n" && length(values) == 0L && nrow(df) > 0L
    if (!whole_only && !is_finite_numeric(values)) {
      abort_samplyr(
        if (value_col == "n") {
          "The values of {.arg n} must be numbers, and not NA, NaN or
           {.code -Inf}."
        } else {
          "The values of {.arg frac} must be finite numbers."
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
        c(
          "The values of {.arg n} must be positive.",
          take_none_hint("n", values)
        ),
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
          "The values of {.arg frac} must be positive.",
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
        "{.arg frac} must be at most 1 for a method without replacement",
        class = "samplyr_error_alloc_frac_wor_bounds",
        call = call
      )
    }
  }

  invisible(NULL)
}

#' Stop with an error for a named size vector whose names do not each
#' identify one stratum
#'
#' Allocation tables reject duplicate keys. Indexing a named vector by name
#' returns the first match, so a repeated name would drop a request without
#' a warning.
#' @noRd
check_allocation_names <- function(x, arg, call = caller_env()) {
  nms <- names(x)
  if (is_null(nms)) {
    return(invisible(NULL))
  }
  if (anyNA(nms) || any(nms == "")) {
    abort_samplyr(
      "Every element of a named {.arg {arg}} must have a stratum name.",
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
  # A `take` stage stores no size: the plan supplies each pool's sample size.
  provides_take <- identical(certainty_plan$role, "take")
  n_is_df <- is.data.frame(n)
  frac_is_df <- is.data.frame(frac)

  if (n_is_df || frac_is_df) {
    if (is_null(strata_vars)) {
      # A table keyed on the parent's units has a sample size per parent.
      table <- if (n_is_df) n else frac
      arg <- if (n_is_df) "n" else "frac"
      quantity <- if (n_is_df) "sample size" else "sampling fraction"
      keyed <- intersect(names(table), parent_vars)
      if (length(keyed) > 0L) {
        abort_samplyr(
          c(
            "{.arg {arg}} is keyed on {.field {keyed}}, the units selected at
             the previous stage, but this stage is not stratified by
             {cli::qty(length(keyed))}{?it/them}.",
            "i" = "For a {quantity} per parent unit, add {.code
                   stratify_by({paste(keyed, collapse = ', ')})} before this
                   {.fn draw}. {.arg {arg}} then gives the {quantity} of each
                   unit."
          ),
          class = "samplyr_error_draw_keyed_by_parent",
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

#' Check a reserve against the method and the sample size
#'
#' The finalization weight drops the unit that stopped the list, so a sample
#' size of 1 gives 0 / 0. A sample size from `frac`, an allocation or a plan
#' is known only at execution.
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
        "{.arg reserve} must be a single whole number of at least 1, or {.code
         Inf} for every unit of the pool.",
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
        "{.arg reserve} requires {.code method = \"srswor\"} or {.code
         \"systematic\"}.",
        "x" = "The method of this stage is {.val {method}}."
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
        "With {.arg reserve}, the main sample size must be at least 2 in every
         pool.",
        "x" = "{.arg n} gives a main sample size of {.val {min(takes)}}.",
        "i" = "With a main sample size of 1, the weight computed when the
               sample is finalized is 0 / 0 if fieldwork stops at the first
               unit of the list."
      ),
      call = call,
      class = "samplyr_error_draw_argument"
    )
  }
  invisible(NULL)
}

#' Stop with an error for a strict capping policy where no fixed sample size
#' can exceed a pool
#'
#' Only a fixed number of units drawn without replacement can exceed a pool.
#' A random-size method has an expected size, a with-replacement method can
#' select more hits than a pool has units, and a rate never exceeds one, so
#' `on_capped = "error"` would have no effect there.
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
    "With {.val {method}}, the sample size is random, so it has no fixed value
     to compare with the pool size."
  } else if (is_multi_hit_method(kind)) {
    "With {.val {method}}, units are selected with replacement, so the sample
     size can exceed the number of units of a pool."
  } else if (plan_take) {
    "{.arg n} is a certainty plan, and the sample size of each PSU is set by
     the plan, so this stage has no separate sample size to check."
  } else if (is_null(n)) {
    "With {.arg frac}, the sample size is a fraction of the pool and cannot
     exceed it."
  }
  if (is_null(reason)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.code on_capped = \"error\"} requires a fixed sample size {.arg n}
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
        "i" = "To use these sizes, remove {.arg alloc} from {.fn stratify_by}.",
        "i" = "To allocate a total with {method_txt}, pass one
               number{total_hint}."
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
      "{.arg mos} (measure of size) is required for PPS methods",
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
      "Numeric balancing variables in {.arg aux} are not supported with {.val
       {method}}.",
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
        "i" = "{.arg spread} is also accepted with a balanced method registered
               with {.code supports_spread = TRUE}.",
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
      c("{.arg spread} coordinates are required for {.val {method}}.", hint),
      call = call,
      class = "samplyr_error_draw_method_argument"
    )
  }
  if (
    method %in% spatial_balanced_methods && (!is_null(aux) || !is_null(bounds))
  ) {
    abort_samplyr(
      "{.arg spread} cannot be combined with {.arg aux} or {.fn bound} for
       {.val {method}}.",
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
        "Specify either {.arg n} (target expected sample size) or {.arg frac},
         not both",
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
          "i" = "Strata are declared stage by stage. Add {.fn stratify_by} before
                 this {.fn draw}, or pass a single value."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    check_allocation_names(n, "n", call = call)
    if (!is_null(names(n)) && length(strata_vars) > 1) {
      abort_samplyr(
        c(
          "A named {.arg n} requires a stage stratified by one variable.",
          "i" = "Give {.arg n} as a data frame with the columns
                 {.val {c(strata_vars, \"n\")}}."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (length(n) > 1 && (is_null(names(n)) || is_null(strata_vars))) {
      abort_samplyr(
        "{.arg n} must be a single number, a named vector or a data frame.",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (any(n <= 0)) {
      abort_samplyr(
        c(
          "{.arg n} must be positive.",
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
        "{.arg frac} must be numeric or a data frame.",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (!is_finite_numeric(frac)) {
      abort_samplyr(
        "{.arg frac} must contain finite numbers.",
        class = "samplyr_error_alloc_frac_non_finite",
        call = call
      )
    }
    if (!is_null(names(frac)) && is_null(strata_vars)) {
      abort_samplyr(
        c(
          "Named {.arg frac} requires stratification at this stage.",
          "i" = "Strata are declared stage by stage. Add {.fn stratify_by} before
                 this {.fn draw}, or pass a single value."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (length(frac) > 1 && is_null(names(frac))) {
      abort_samplyr(
        "{.arg frac} must be a single number, a named vector or a data frame.",
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    check_allocation_names(frac, "frac", call = call)
    if (!is_null(names(frac)) && length(strata_vars) > 1) {
      abort_samplyr(
        c(
          "A named {.arg frac} requires a stage stratified by one variable.",
          "i" = "Give {.arg frac} as a data frame with the columns
                 {.val {c(strata_vars, \"frac\")}}."
        ),
        class = "samplyr_error_alloc_invalid_input_type",
        call = call
      )
    }
    if (any(frac <= 0)) {
      abort_samplyr(
        c(
          "{.arg frac} must be positive.",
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
        "{.arg frac} must be at most 1 for a method without replacement",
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
        "{.arg prn} with {.code method = \"srswor\"} requires a version of
         sondage that supports permanent random numbers for simple random
         sampling.",
        "x" = "The installed version of sondage does not support them.",
        "i" = "Update sondage, or omit {.arg prn}."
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

#' The hint for a stratum with no selected units, as in cut-off sampling
#'
#' With `values`, the hint is given only when one of them is zero. Without,
#' it is the form for a stratum excluded from the allocation.
#' @noRd
take_none_hint <- function(arg, values = NULL) {
  if (is_null(values)) {
    return(c(
      "i" = "If no unit of a stratum is to be selected, such as the take-none
             stratum of a cut-off design, remove its units from the frame."
    ))
  }
  if (!any(values == 0)) {
    return(NULL)
  }
  c(
    "i" = paste0(
      "To exclude a stratum from which no unit is selected, such as the ",
      "take-none stratum of a cut-off design, remove its units from the frame ",
      "and its entry from {.arg ",
      arg,
      "}."
    )
  )
}

#' Stop with an error for a plan's per-stratum sample sizes at a stage with
#' no strata
#'
#' Identifies the stratification of the nearest earlier stage, which is the
#' one on which a multistage allocation is keyed.
#' @noRd
abort_plan_unstratified <- function(design, stage, call = caller_env()) {
  earlier <- Filter(
    Negate(is_null),
    lapply(design$stages[seq_len(stage - 1L)], function(s) s$strata$vars)
  )
  vars <- if (length(earlier)) earlier[[length(earlier)]]
  abort_samplyr(
    c(
      "The svyplan plan has a sample size for each of its strata, and stage
       {stage} has no strata to match them.",
      "i" = if (length(vars)) {
        "Strata are declared stage by stage, so repeat the stratification at
         this stage, {.code {paste0('stratify_by(', paste(vars, collapse = ',
         '), ')')}}, before {.fn draw}."
      } else {
        "Add {.fn stratify_by} with the plan's strata before {.fn draw}."
      }
    ),
    class = "samplyr_error_alloc_invalid_input_type",
    call = call
  )
}
