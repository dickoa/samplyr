#' Reserve lists for units that fail in the field
#'
#' A reserve list is the form of field substitution for which samplyr
#' computes weights. In each pool, such as the listing of one enumeration
#' area, the main sample and a reserve are drawn together, and the list is
#' put in a random order. The office releases the reserve one unit at a
#' time, one for each unit that fails, until the pool has its main sample
#' size of respondents or the list ends. The list and its order are part of
#' the design, so the weights of the respondents follow from the record of
#' the fieldwork.
#'
#' Many national survey programs, the DHS and MICS among them, allow no
#' substitution and adjust for nonresponse in the weights. A reserve list is for
#' a protocol that substitutes, and is not a reason to adopt one.
#'
#' # Workflow
#'
#' `draw(n = 8, reserve = 4)` requests a main sample of 8 units and a list
#' of 12 in each pool. [execute()] draws the list with the method of the
#' stage and adds `.reserve_k`, which is 0 for the main sample and gives the
#' release rank 1 to 4 of the reserve units. The weight at that stage is the
#' inverse of the inclusion probability of the whole list. The field works
#' the main sample, releases reserve units in order, and records a code for
#' every unit released. `execute(sample, response_status = result)` reads
#' those codes, finalizes each pool, and returns the respondents with their
#' weights. Export a sample, use it as the frame of a new phase, or pass it
#' to [share_weights()] or [stack_frames()] only after its reserve is
#' finalized. A list drawn with `execute(reps = )` is finalized one
#' replicate at a time, from `dplyr::filter(sample, .replicate == r)`.
#'
#' Under a parent drawn with replacement, such as an enumeration area
#' selected twice by `"srswr"` or `"pps_multinomial"`, a list is drawn for
#' each hit, identified by `.draw_k`. Each list is a separate pool, finalized
#' and exported separately, so a household listed under two hits can have a
#' different code under each.
#'
#' A reserve at the first stage, such as reserve enumeration areas for areas
#' that cannot be reached, is finalized before the next stage is drawn.
#' Execute it with `stages = 1`, finalize it, then continue with
#' `execute(finalized, listing)`. More generally, a stage below the reserve,
#' or a new phase, is drawn from the finalized sample, and [execute()] stops
#' with an error when it would be drawn from the list.
#'
#' A sample is finalized once. A pool whose eligible units include no
#' respondent returns no rows, and its weight is passed to the export.
#' [write_design()] records the finalization for [replay_design()], which
#' rebuilds each code of the response status column from its leading digit.
#'
#' # Field protocol
#'
#' The weights are valid only if the fieldwork follows this protocol.
#' - The office holds the reserve and releases units in `.reserve_k` order.
#'   Interviewers receive a released unit as an ordinary assignment.
#' - Every failure releases one unit, whether the unit refused, was never
#'   found, or was ineligible.
#' - Work in a pool stops when it reaches its main sample size of
#'   respondents or when the list ends. An earlier stop is allowed only for a
#'   reason that does not depend on the results in the pool, such as
#'   insecurity or the end of the field period.
#' - Reserve units have the same contact rules as the main sample. When they
#'   receive fewer visits, or interviewers try less because a reserve exists,
#'   the estimates have a bias that no weight removes (Vehovar 1999).
#'
#' # Response status codes
#'
#' The column named by `response_status` contains the final disposition of
#' each released unit, in the terms of the AAPOR Standard Definitions. It
#' records whether the unit was eligible as well as whether it responded. A
#' code is classified by its leading digit, so `2.24` and `"2.24"` are both
#' an eligible noninterview, and four words name the four categories.
#'
#' | Code | Word             | Meaning                                 |
#' |------|------------------|-----------------------------------------|
#' | 1    | `"interview"`    | complete or partial interview           |
#' | 2    | `"noninterview"` | eligible, not interviewed               |
#' | 3    | `"unknown"`      | eligibility never established           |
#' | 4    | `"ineligible"`   | not eligible, such as a vacant dwelling |
#'
#' `NA` marks a reserve unit that was never released. A survey that treats a
#' partial interview as a break-off codes it 2. The code of a unit of unknown
#' eligibility determines its eligibility. Code 3 estimates it from the
#' resolved units of the pool, as the proportional allocation of AAPOR does,
#' code 2 counts it as eligible, and code 4 as ineligible. Many field systems
#' record a household where no one was found as a noncontact, which AAPOR
#' keeps for dwellings known to be occupied. Coding such a unit 2 counts it
#' as eligible.
#'
#' # Weights
#'
#' Before finalization, `.weight_k` at the reserve stage is the inverse of
#' the inclusion probability of the list, `N / (n + reserve)` in a pool large
#' enough for the whole list. That weight describes the list, not the units
#' interviewed.
#'
#' At finalization, each pool is read in release order up to the unit that
#' brought it to its main sample size. The eligible units of the pool are
#' estimated from the units worked, and the estimate is shared among the
#' respondents. For a pool of `N` units with `k` units worked, `e` of them
#' eligible, `u` of unknown eligibility and `n_r` respondents, the weight is
#' \deqn{w = \frac{N (e - s)}{(k - s - u) \, n_r}}{w = N * (e - s) / ((k - s - u) * n_r)}
#' where `s` is 1 when the pool stopped at its main sample size and 0
#' otherwise. The eligible count is unbiased over the release order when the
#' eligibility of every unit worked is resolved. A unit of unknown
#' eligibility counts as eligible at the rate of the resolved units of the
#' pool. A unit released after the stop is dropped with its interview. A pool
#' stopped early is finalized from the units worked, and a pool whose main
#' sample covers its whole listing from its known count.
#'
#' The weighted total of the respondents estimates the total of the eligible
#' units only when, within each pool, the eligible units that did not
#' respond are like those that did. A reserve does not remove a nonresponse
#' related to the outcome. Where that assumption holds, the total is
#' unbiased under `method = "srswor"`. Under `"systematic"`, a total can be
#' biased, depending on the frame order. A weighting adjustment on auxiliary
#' information, as described in the nonresponse section of
#' `vignette("survey-analysis")`, reduces such a bias.
#'
#' For a pool without a respondent whose units worked are all of unknown
#' eligibility, the eligible count is the resolved rate of the pools in the
#' same strata, or the pool size when none of them resolved a unit. Both are
#' assumptions about the pool.
#'
#' [summary()] reports the counts per pool, the number of pools that ran
#' out, stopped early, released too many units or ended with no respondent,
#' and the realized `eligibility_rate` and `resp_rate` (AAPOR's RR4), named
#' as the svyplan arguments, for the plan of the next round. It also reports
#' the standard deviation between pools of the share of units worked that
#' responded, net of the sampling variation within each pool.
#'
#' # Export
#'
#' Every export, [design_effect()], [effective_n()] and [varcomp()] require a
#' finalized reserve, because the weights of an unfinalized sample describe
#' the whole list. [as_svydesign()] and [as_svrepdesign()] export a finalized
#' sample by ultimate clusters. The respondents of the finalized stage are a
#' random subset of a respondent count that was not observed, so the finite
#' population correction of that stage is unknown, and every stage is
#' included in the totals of the primary units. The share of each pool's
#' eligible units that responded is treated as fixed. In a one-stage design,
#' a pool whose units were all worked, each with a known eligibility and
#' every eligible unit a respondent, is a census: each of its units is a
#' separate stratum and adds no variance.
#'
#' A two-phase export, [share_weights()], and the `"mrbbootstrap"` and
#' `"rwyb"` replicates of [as_svrepdesign()] build the stages one by one and
#' are not available for a finalized reserve. An occasion of a master with a
#' reserve cannot be exported, finalized or not, and the finalized master
#' is exported as a whole. A schedule that opens several cohorts per panel
#' accepts no reserve at any stage.
#'
#' The export functions add one row for each unit found ineligible among the
#' units the eligible count is estimated from, at the weight of the stages above
#' times the pool size over the number of units counted. The weights of the pool
#' then add up to its size at every stage, and the variance treats the eligible
#' count as estimated. These rows have `NA` in every column except the strata,
#' the weight and the response status column, which contains the ineligible code
#' in the type of the column (`4`, `"ineligible"`, or a factor level of that
#' name, added if absent). Estimate for the eligible population as a domain:
#' ```r
#' svy <- as_svydesign(finalized)
#' survey::svytotal(~income, svy, na.rm = TRUE)
#' survey::svymean(~income, subset(svy, result != "ineligible"))
#' ```
#' `na.rm = TRUE` and `subset()` keep those rows in the variance, and
#' removing them before the export understates it. Below the first stage the
#' rows are in the primary unit of their pool, and a primary unit whose
#' units are all ineligible is kept as a zero total.
#'
#' A primary unit selected with certainty, with the reserve at the next
#' stage, is a separate stratum whose pools are exported as first-stage
#' pools are. The finite population correction of the first stage is left
#' out, which overstates the variance where the first-stage sampling
#' fraction is large.
#'
#' For a pool whose eligible units include no respondent, the export functions
#' add one row per eligible unit that did not respond, coded as an eligible
#' noninterview (`2`, `"noninterview"`, or a factor level of that name), and
#' warn. A pool estimated to have no eligible unit is exported as ineligible.
#' When every unit worked is of unknown eligibility, one more row, coded as
#' ineligible, accounts for the units estimated to be ineligible. That row
#' identifies no unit of the field record, so [as_svrepdesign()] stops with an
#' error on a [stack_frames()] collection that includes that row.
#'
#' Until a nonresponse adjustment moves the weight of these rows to
#' respondents, that weight is left out of estimates. Use
#' [svrep::redistribute_weights()] on a replicate design, or calibrate the
#' respondents with [survey::calibrate()] through indicators that are 0 on the
#' added rows and without an intercept. Estimates still require `na.rm = TRUE`
#' after either adjustment.
#'
#' After a stage below the reserve is drawn, a pool with a positive estimate of
#' eligible units and no respondent has no units with a weight at that stage,
#' and the export functions stop with an error. Export before drawing it, or
#' merge the stratum with an adjacent stratum in the design.
#'
#' In a frame stack, each added row is composited with the membership of the
#' unit it stands for, which the finalization records, so the membership
#' columns must be on the list before it is finalized
#' ([as_svrepdesign.frame_stack()]).
#'
#' # Other forms of substitution
#'
#' Other forms of substitution change the design in a way that no weight
#' records, and samplyr does not support them. These include substitutes
#' matched to the failed unit, substitutes chosen by the interviewer, and
#' substitutes drawn at random only when a unit fails, because nothing then
#' records the pool or the order. Reserve batches, released together in
#' every pool and worked in full, are drawn as panels of a master sample
#' ([panel_assignment]).
#'
#' # Planning a reserve
#'
#' Plan the main sample net of the units replaced from the reserve. A svyplan
#' plan whose `eligibility_rate` or `resp_rate` is below 1 inflates the main
#' sample for the same losses, so fieldwork in a pool continues until it has
#' more respondents than the plan requires, and [draw()] warns for such a plan
#' with a reserve. Reserve units are released for ineligible units as well as
#' for nonrespondents. For a main sample at a stage above the last, the rate is
#' the response rate of that stage, such as `resp_rate_1` for PSUs. When the
#' indicator concerns persons, `resp_rate` can contain the response rate of
#' persons in responding units, who are not replaced from a reserve of units.
#' That rate can then be kept, while an `eligibility_rate` below 1 is set to 1.
#'
#' Size the reserve so that a list rarely runs out. With `p` the share of
#' released units that end as respondents, the product of `eligibility_rate`
#' and `resp_rate`, the list length `L` must make the probability of at
#' least `n` respondents among `L` units high, as computed by
#' `1 - pbinom(n - 1, L, p)`. A list sized for the mean of `p` runs out more
#' often when `p` varies between pools, and the spread reported by
#' [summary()] gives that variation for the next round. `reserve = Inf`
#' lists every unit of each pool in random order, and the list weight of
#' that stage is then 1.
#'
#' A reserve can help reach the main sample size of respondents in each
#' pool. Nonresponse can still bias estimates when respondents differ from
#' nonrespondents on the outcome (Vehovar 1999, Lynn 2004).
#'
#' @references
#' AAPOR (2016). *Standard Definitions: Final Dispositions of Case Codes and
#' Outcome Rates for Surveys*. Ninth edition. American Association for Public
#' Opinion Research.
#'
#' Lynn, P. (2004). The use of substitution in surveys. *The Survey
#' Statistician*, 49, 14-16.
#'
#' Vehovar, V. (1999). Field substitution and unit nonresponse. *Journal of
#' Official Statistics*, 15(2), 335-350.
#'
#' @seealso [draw()] for `reserve`, [execute()] for `response_status`,
#'   [as_svydesign()] for export.
#'
#' For the conditions of the weights, the sizing of a reserve, the adjustment
#' of pools without a respondent and reserve batches, see
#' [Replacing from an ordered reserve list](https://www.stats4d.com/sampling-design-r-book/chapters/17-nonresponse-replacement.html#sec-reserve-lists)
#' in the book *Survey Sampling Design with R*.
#'
#' @examples
#' ## Two enumeration areas per region, then 8 households and a reserve of 4
#' frame <- bfa_eas[bfa_eas$households >= 20, ]
#' design <- sampling_design() |>
#'   add_stage(label = "EA") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 2, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Household") |>
#'     draw(n = 8, reserve = 4)
#' ea_sample <- execute(design, frame, stages = 1, seed = 2026)
#' # One row per selected EA
#' eas <- unique(as.data.frame(ea_sample)[c("ea_id", "households")])
#' listing <- data.frame(ea_id = rep(eas$ea_id, eas$households))
#' listing$hh_id <- ave(listing$ea_id, listing$ea_id, FUN = seq_along)
#' set.seed(1)
#' listing$members <- 1 + rpois(nrow(listing), 4)
#' listed <- execute(ea_sample, listing, seed = 2027)
#' table(listed$.reserve_2)
#'
#' ## Simulate the fieldwork
#' # Work the main sample, then the reserve in order, until 8 interviews or
#' # the end of the list.
#' set.seed(3)
#' listed$latent <- sample(
#'   c("interview", "noninterview", "unknown", "ineligible"),
#'   nrow(listed), replace = TRUE, prob = c(0.7, 0.15, 0.05, 0.1)
#' )
#' work <- function(rank, latent) {
#'   o <- order(rank)
#'   hit <- latent[o] == "interview"
#'   out <- latent[o]
#'   out[cumsum(hit) - hit >= 8] <- NA
#'   out[order(o)]
#' }
#' listed <- dplyr::mutate(listed, result = work(.reserve_2, latent),
#'                         .by = ea_id)
#'
#' ## Finalize each pool from the codes and keep the respondents
#' finalized <- execute(listed, response_status = result)
#' summary(finalized)
#'
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   svy <- as_svydesign(finalized)
#'   survey::svytotal(~members, svy, na.rm = TRUE)
#' }
#'
#' @family reference topics
#' @name reserve_lists
NULL
