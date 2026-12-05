#' Compute pairwise joint expectations from a sample
#'
#' Reconstructs the second-order design quantities for PPS stages. For
#' without-replacement (WOR) stages, this produces the joint
#' inclusion probabilities \eqn{\pi_{kl}}{pi_kl}. For with-replacement
#' (WR) and PMR stages, this produces the joint expected hits
#' \eqn{E(n_k \cdot n_l)}{E(n_k * n_l)}.
#'
#' Without `frame`, the computation uses the frame digest recorded at
#' execution, so a sample that traveled without its (possibly
#' confidential) frame still yields joint expectations at the method's
#' stated quality. This needs each pool's exact chances, which the
#' digest always holds for cluster stages and constant-chance element
#' stages, but for element stages with varying chances only under
#' `execute(frame_digest = "full")`. A summarized digest refuses rather
#' than approximates, so pass the frame instead. An exact record of
#' approximate targets does not make their probabilities exact. A
#' supplied frame must keep the pools the sample was drawn from, as `frame`
#' describes, and its units must be uniquely identifiable within each
#' stratum/cluster group by their column values.
#'
#' A sample drawn from separately supplied stage registers needs either
#' its intact digest or all of those registers, in the order they were
#' supplied. One frame is refused,
#' because a lower-stage register holds no rows for the population an
#' upper stage selected from.
#'
#' @inheritParams as_svydesign
#' @param frame The frame originally passed to [execute()]. A data
#'   frame is the one shared frame. An ordered list of data frames is
#'   the stage registers, one per executed stage, in the order they
#'   were supplied to [execute()]. Either way each frame must contain
#'   the columns its stage sampled on (strata variables, cluster
#'   variables, measure of size). When `NULL` (the default), the
#'   computation uses the frame digest recorded on the sample instead.
#'
#'   The frame is checked against the digest recorded at execution.
#'   Other columns, another row order or other column types are accepted
#'   when every pool keeps the size and selection chances the sample was
#'   drawn with. Rows added or removed, a changed design value or a
#'   missing design column are refused, and so is any difference at all
#'   for a stage whose method depends on row order (`systematic`,
#'   `pps_systematic`, `pps_systematic_mr`, `pps_chromy`, registered
#'   methods), whose matrix is
#'   that of the order. The chances the frame gives each sampled unit must
#'   also be those it was drawn with, its certainty and the whole part of
#'   its expected hits exactly, which another version of samplyr or sondage
#'   can change on the same frame. Under `frame_digest = "none"` the frame
#'   itself cannot be compared, and a warning says so.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages An integer vector of stage numbers to compute, or
#'   `NULL` (default) to compute all PPS stages.
#'   Non-PPS stages produce `NULL` entries in the returned list.
#' @param period,subround Two occasions of a scheduled master, which select
#'   activation mode. The result then describes how those two occasions of
#'   the rotation overlap rather than how the master was selected. They are
#'   matched as pairs, as in [execute()], and must name exactly two occasions,
#'   such as `period = c(2, 3)` on a schedule without subrounds, or
#'   `period = c(1, 2), subround = c(2, 1)` for month 2 of quarter 1 and
#'   month 1 of quarter 2. Give the same occasion twice for the joint
#'   expectation within one occasion. `NULL` (default) keeps the stage
#'   behavior. Mutually exclusive with `stages`, `frame`, `nsim` and
#'   `seed`, none of which activation mode uses.
#' @param nsim Positive integer number of simulations (default 10000),
#'   forwarded to registered WR `joint_fn`s that explicitly declare an
#'   `nsim` formal. Every built-in method computes its matrix exactly and
#'   ignores it.
#' @param seed Single integer seeding a registered method's simulation
#'   (default 1), which the built-in methods ignore. The session's random
#'   stream is restored afterwards, so the result is an exact function of
#'   the sample, `nsim` and `seed`, and calling this never moves a later
#'   [execute()].
#'
#' @return With `period`, a tibble with one row per block of the frozen
#'   assignment, described in the "Activation mode" section. Otherwise a
#'   named list of length equal to the number of executed stages. Each
#'   element is either:
#'   - For PPS WOR stages: a square matrix of joint inclusion
#'     probabilities \eqn{\pi_{kl}}{pi_kl}, usable with
#'     [survey::ppsmat()].
#'   - For PPS WR/PMR stages (`pps_multinomial`, `pps_chromy`,
#'     `pps_systematic_mr`): a square matrix of joint expected hits
#'     \eqn{E(n_k \cdot n_l)}{E(n_k * n_l)}.
#'   - `NULL` for non-PPS stages (SRS, systematic) or stages not
#'     requested via the `stages` argument.
#'
#'   Rows and columns are the stage's sampled units in the order they first
#'   appear in the rows [as_svydesign()] exports. These are the sample's
#'   rows, followed by a zero row for each selected primary unit whose
#'   later stages selected nothing. For a sample with one row per stage-1
#'   unit, the stage-1 matrix therefore follows the exported rows, which is
#'   how [survey::ppsmat()] uses it. At a WR stage, repeated hits of the same
#'   population unit appear once, so dimensions match the number of
#'   distinct sampled units (or clusters). At a later stage below a WR
#'   parent, each parent draw occurrence defines a separate conditional
#'   block, so the same child population identity can appear in more
#'   than one block.
#'
#'   Each matrix is dense and covers every sampled unit of the stage,
#'   across pools as well as within them, so `m` sampled units take
#'   \eqn{8 m^2}{8 m^2} bytes: about 80 MB at 3,200 units, 0.8 GB at 10,000
#'   and 12.8 GB at 40,000. For a large stage, request only the stages
#'   needed with `stages`.
#'
#' @details
#' Each PPS stage's full-population first-order quantities are rebuilt
#' from its method and measure of size, with per-stratum targets (n_h)
#' replayed from the allocation [execute()] used (proportional, Neyman,
#' optimal, etc.), so they match those at sampling time. The matching
#' sondage joint function then gives the submatrix of sampled units.
#'
#' For stratified or conditional (within-cluster) stages, joint
#' quantities are computed independently within each group, and
#' cross-group entries are products of the marginal chances. The rows are
#' then put in the order the units first appear in the sample, so the units
#' of one group need not be contiguous. Below a WR
#' parent, pair the matrix with stage-specific identities in this order,
#' not blindly with every sample row when descendants duplicate a
#' selected unit.
#'
#' With certainty selections (\eqn{\pi_i = 1}{pi_i = 1}) in a WOR design,
#' the joint probabilities of the non-certainty units are computed from
#' the reduced \eqn{\pi}{pi} vector, and the full matrix is reassembled
#' with \eqn{\pi_{ij} = 1}{pi_ij = 1} for certainty pairs and
#' \eqn{\pi_{ij} = \pi_j}{pi_ij = pi_j} for certainty x non-certainty
#' pairs. A certainty rule at a WR or PMR stage takes each certainty unit
#' once, so its hit count is 1 whatever the draw:
#' \eqn{E(n_i n_j) = 1}{E(n_i * n_j) = 1} for two certainty units, the
#' diagonal included, and \eqn{E(n_i n_j) = E(n_j)}{E(n_i * n_j) = E(n_j)}
#' when only \eqn{i}{i} is one. The other units are drawn with the
#' remaining hits over their own sizes.
#'
#' A second phase drawn within each final-stage pool of phase 1, by equal
#' probabilities, is exported by [as_svydesign()] as phase 1's design with a
#' smaller final take. Its matrices are that design's: each stage above the
#' last is phase 1's, computed from phase 1's digest or from `frame`, which
#' is then phase 1's frame, in the order of the rows it exports, and
#' `stages` numbers the stages of that design. The last stage draws by equal
#' probabilities and has no matrix.
#'
#' # Exact vs. approximate computation
#'
#' The accuracy of the returned matrix depends on the sampling method, as
#' the two tables below show. [variance_estimation] covers how a matrix
#' enters a variance estimate.
#'
#' # Joint inclusion probabilities of methods without replacement
#'
#' Every matrix here comes from `sondage::joint_inclusion_prob()`.
#'
#' | Method           | Quality                                       |
#' |------------------|-----------------------------------------------|
#' | `pps_cps`        | **Exact**, Aires' formula                     |
#' | `pps_sampford`   | **Exact**, Sampford design                    |
#' | `pps_systematic` | **Exact**, circular-interval overlap          |
#' | `pps_poisson`    | **Exact**, independent draws                  |
#' | `pps_brewer`     | **Exact** on a small pool, else approximate\eqn{^*} |
#' | `pps_sps`        | **Approximate**, high-entropy                 |
#' | `pps_pareto`     | **Approximate**, high-entropy                 |
#' | `cube`           | **Approximate** when unconstrained            |
#' | `lpm2`           | Unavailable, spatial spreading not represented |
#' | `scps`           | Unavailable, spatial spreading not represented |
#' | registered       | From the method's `joint_fn`                  |
#'
#' Poisson draws are independent, so
#' \eqn{\pi_{kl} = \pi_k \pi_l}{pi_kl = pi_k * pi_l}. Unconstrained cube
#' uses the high-entropy approximation too.
#'
#' Systematic PPS commonly has zero pair probabilities. Its exact matrix
#' describes the design, but a zero pair probability rules out a
#' design-unbiased variance estimator, and near-zero pairs make it unstable.
#'
#' \eqn{^*} With two draws left in a selection pool after its certainty units,
#' Brewer's method has joint probabilities in closed form, which are those of
#' Sampford's method (Brewer 1975). With more draws their cost grows
#' combinatorially with the sample size (Brewer 1975, sec. 3), so sondage
#' computes them exactly on a pool small enough to enumerate: any take among 20
#' units or fewer, and up to five draws among about 55. [sondage::method_spec()]
#' states the rule. A larger pool takes the high-entropy approximation, which is
#' \eqn{O(N^2)}{O(N^2)}. It assumes the design is close to the maximum-entropy
#' design with the same marginal \eqn{\pi_i}{pi_i} (\enc{Hájek}{Hajek} 1964;
#' Brewer and Donadio 2003), which strong ordering, balancing or extreme
#' probabilities can break, so validate variance and interval coverage for the
#' intended design and population. SPS and Pareto also enter it with approximate
#' first-order targets. Under a fixed size a unit's joint probabilities with the
#' others sum to \eqn{(n - 1)\pi_k}{(n - 1) pi_k}. Where the approximate matrix
#' of a selection pool misses that beyond sondage's tolerance, the stage is
#' reported in one warning (`samplyr_warning_joint_approximation`). The check
#' uses row sums, so a matrix that passes it can still be far off for some
#' pairs. The approximation can give two units of large chance a joint
#' probability above \eqn{\pi_k \pi_l}{pi_k pi_l}, so a Sen-Yates-Grundy
#' variance built on it can be negative.
#'
#' Bounded cube, LPM2, and SCPS designs are refused, because count
#' constraints and spatial spreading alter pairwise selection beyond the
#' approximation. [variance_estimation] gives their replicate variance.
#'
#' A method registered with `sondage::register_method()` has the joint
#' probabilities its `joint_fn` returns, and their accuracy is that of the
#' function. A method registered without `joint_fn` is refused, and so is a
#' registered method drawn with `spread`.
#'
#' A stage that draws a certainty plan's zones treats each zone as a draw of its
#' own, so PSUs of different zones have the product of their chances. It needs
#' `frame`, since the digest does not record the zone mates of a selected PSU. A
#' plan drawing one PSU per zone is refused. Two PSUs of one zone are never
#' drawn together, so no unbiased variance estimator can use its matrix.
#'
#' # Joint expected hits of methods with replacement or minimum replacement
#'
#' The matrices come from `sondage::joint_expected_hits()`.
#'
#' | Method              | Quality                                       |
#' |---------------------|-----------------------------------------------|
#' | `pps_multinomial`   | **Exact**, analytic                           |
#' | `pps_systematic_mr` | **Exact**, analytic, zero pairs possible      |
#' | `pps_chromy`        | **Exact**, closed form                        |
#' | `cube_wr`           | Refused, no known joint expected hits         |
#' | registered          | From the method's `joint_fn`                  |
#'
#' For `pps_multinomial`, \eqn{E(n_k \cdot n_l) = n(n-1) p_k p_l + n p_k
#' \mathbf{1}_{k=l}}{E(n_k * n_l) = n(n-1) p_k p_l + n p_k 1(k=l)}. For
#' `pps_chromy`, sondage takes the whole part of each unit's expected hits with
#' certainty and runs Chromy's procedure on the fractional parts from a random
#' start of the circular list, the randomized procedure whose joint
#' probabilities Chauvet (2021) gives in closed form, so the matrix is exact.
#'
#' `pps_systematic_mr` uses one random start, so its matrix follows from the
#' overlap of the units' intervals on the cumulated sizes, in the order of
#' the pool. Two units whose intervals are never covered by one random start
#' have \eqn{E(n_k \cdot n_l) = 0}{E(n_k * n_l) = 0}. Such a pair is never
#' in one sample, so the matrix of the sampled units does not show the zero.
#' It still rules out a design-unbiased variance estimator from one sample,
#' which is why the export treats the stage as drawn with replacement
#' ([variance_estimation]).
#'
#' # Activation mode
#'
#' A scheduled master assigned every unit to a panel at its draw and froze
#' the block-by-panel quotas, so how two occasions of the rotation overlap
#' is already determined. `joint_expectation(master, period = , subround =
#' )` reads it from the record for two occasions, `t` first and `u` second,
#' with neither the frame nor a simulation.
#'
#' Conditional on the frozen quotas, the panels inside a block of `m` assignment
#' units are an arrangement of that block's labels. Writing \eqn{a_t}{a_t} and
#' \eqn{a_u}{a_u} for the units the panels active at each occasion take from the
#' block, and \eqn{a_{tu}}{a_tu} for those active at both:
#'
#' \deqn{P(i \in W_t) = a_t / m}{P(i in W_t) = a_t / m}
#' \deqn{P(i \in W_t, i \in W_u) = a_{tu} / m}{P(i in W_t and W_u) = a_tu / m}
#' \deqn{P(i \in W_t, j \in W_u) = \frac{a_t a_u - a_{tu}}{m (m - 1)}}{P(i in W_t, j in W_u) = (a_t a_u - a_tu) / (m (m - 1))}
#'
#' for units \eqn{i \neq j}{i != j} of one block, and the product of the
#' marginals for units of different blocks, whose arrangements are drawn
#' independently. The within-occasion case is the third expression at `t == u`.
#'
#' The result has one row per block and stays small at any sample size,
#' yet every entry of the full matrix is recoverable from it, since within
#' a block the joints take only two values. The conditional covariance
#' kernel is block-diagonal, and the joint-probability matrix is not,
#' because across blocks the joint is \eqn{p_i p_j}{p_i p_j}, generally not
#' zero, while the covariance is zero.
#'
#' `pool`, `stratum`, `class` and `block` identify the block, and
#' `period_t`, `subround_t`, `period_u` and `subround_u` the two occasions,
#' in the order given. `units` is \eqn{m}{m}. `take_t` and `take_u` are
#' \eqn{a_t}{a_t} and \eqn{a_u}{a_u}, and `shared` is \eqn{a_{tu}}{a_tu}.
#' `prob_t` and `prob_u` are the marginals. `joint_same` and `joint_distinct`
#' are the two joint expectations, the conditional counterparts of what
#' \enc{Tillé}{Tille} (2020, sec. 8.2.2) calls the longitudinal and the
#' joint longitudinal inclusion probabilities. `has_pair` is `FALSE` for a
#' block of one unit, where no distinct pair exists and `joint_distinct` is
#' `NA` rather than zero.
#'
#' Quotas are frequently unequal, because a pool that is not a multiple of
#' the block size gives one block an extra unit, so they are read from the
#' record rather than derived from the panel count. A certainty block is
#' permanent and takes every unit at every occasion, which makes
#' `joint_distinct` exactly one.
#'
#' These are joint expectations of the activation indicators, conditional
#' on the phase-1 units and the frozen quotas, not the unconditional joint
#' inclusion probabilities of the two-phase design, which also carry the
#' master's own pairwise term. How the two combine for a variance of change
#' is not settled here. [as_svydesign()] exports an occasion for ordinary
#' totals.
#'
#' Activation mode takes a master, not a materialized occasion, so neither of
#' the two occasions needs to have been materialized.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' # A single-stage stratified Sampford sample, whose joint matrix is exact
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 5, method = "pps_sampford", mos = households) |>
#'   execute(bfa_eas, seed = 2025)
#'
#' jip <- joint_expectation(sample, bfa_eas)
#'
#' # survey matches the matrix by row, one row per sampled unit, and YG selects
#' # the Sen-Yates-Grundy form for fixed-size sampling without replacement
#' svy <- as_svydesign(sample, pps = survey::ppsmat(jip[[1]]), variance = "YG")
#' survey::svytotal(~population, svy)
#'
#' # A CPS sample, also with an exact joint matrix, drawn from one register
#' # per stage passes the registers as a list
#' regions <- dplyr::distinct(bfa_eas, region, .keep_all = TRUE)
#' registers <- sampling_design() |>
#'   add_stage("Regions") |>
#'     cluster_by(region) |>
#'     draw(n = 3, method = "pps_cps", mos = households) |>
#'   add_stage("EAs") |>
#'     draw(n = 12) |>
#'   execute(regions, bfa_eas, seed = 2025)
#'
#' jip_registers <- joint_expectation(registers, list(regions, bfa_eas))
#'
#' @examples
#' # Activation mode: how far two occasions of a rotation overlap. Four
#' # panels rotate two at a time, so each is live for two consecutive occasions.
#' rotation <- data.frame(
#'   panel = rep(1:4, times = 4),
#'   period = rep(1:4, each = 4),
#'   active = c(
#'     TRUE, TRUE, FALSE, FALSE,
#'     FALSE, TRUE, TRUE, FALSE,
#'     FALSE, FALSE, TRUE, TRUE,
#'     TRUE, FALSE, FALSE, TRUE
#'   )
#' )
#'
#' master <- sampling_design() |>
#'   draw(n = 40) |>
#'   execute(bfa_eas, seed = 2025, panels = rotation)
#'
#' # Occasions 1 and 2 share one panel of the two each activates.
#' joint_expectation(master, period = c(1, 2))
#'
#' # The same occasion twice gives the joint expectation within one occasion.
#' joint_expectation(master, period = c(2, 2))
#'
#' @references
#' High-entropy approximation:
#' \enc{Hájek}{Hajek}, J. (1964). Asymptotic theory of rejective sampling with
#' varying probabilities from a finite population.
#' \emph{Annals of Mathematical Statistics}, 35(4), 1491-1523.
#'
#' Brewer, K. R. W. and Donadio, M. E. (2003). The high entropy variance of the
#' Horvitz-Thompson estimator. \emph{Survey Methodology}, 29(2), 189-196.
#'
#' Exact conditional Poisson (CPS) joint probabilities:
#' Aires, N. (1999). Algorithms to find exact inclusion probabilities for
#' conditional Poisson sampling and Pareto \eqn{\pi}{pi}ps sampling designs.
#' \emph{Methodology and Computing in Applied Probability}, 1(4), 457-469.
#' \doi{10.1023/A:1010091628740}
#'
#' Chromy's sequential procedure:
#' Chauvet, G. (2021). A note on Chromy's sampling procedure.
#' \emph{Journal of Survey Statistics and Methodology}, 9(5), 1050-1061.
#' \doi{10.1093/jssam/smaa025}
#'
#' Exact Brewer joint probabilities:
#' Brewer, K. R. W. (1975). A simple procedure for sampling
#' \eqn{\pi}{pi}pswor. \emph{Australian Journal of Statistics}, 17(3),
#' 166-172.
#'
#' Occasions of a repeated survey:
#' \enc{Tillé}{Tille}, Y. (2020). \emph{Sampling and Estimation from Finite
#' Populations}. Wiley, sec. 8.2.
#'
#' The variance estimator these underlie:
#' Berger, Y. G. (2004). A simple variance estimator for unequal probability
#' sampling without replacement. \emph{Journal of Applied Statistics},
#' 31(3), 305-315.
#'
#' @seealso [as_svydesign()] for the default export using Brewer's
#'   approximation, [survey::ppsmat()] for wrapping joint matrices
#'
#' @family diagnostics
#' @export
joint_expectation <- function(
  x,
  frame = NULL,
  ...,
  stages = NULL,
  period = NULL,
  subround = NULL,
  nsim = 10000L,
  seed = 1L
) {
  check_keyword_args(
    enquos(...),
    c("stages", "period", "subround", "nsim", "seed")
  )
  if (!inherits(x, "tbl_sample")) {
    abort_samplyr(
      "{.arg x} must be a {.cls tbl_sample} object.",
      class = "samplyr_error_sample_expected"
    )
  }
  check_single_replicate(x, "joint_expectation")
  check_sample_unmodified(x, "joint_expectation")
  check_prn_repeated_parent(x, "joint_expectation")
  check_weight_contract_joint(x, "joint_expectation")
  check_no_materialized_occasion(x, "joint_expectation")
  # A second phase drawn within phase 1's final pools is exported as phase
  # 1's design with a smaller final take, so its matrices are that design's:
  # read from phase 1's frame or digest, in the order of the rows it exports.
  drawn_from <- x
  composed <- composed_within_pool(x)
  if (!is_null(composed)) {
    drawn_from <- get_prev_phase(x)$sample
    x <- composed
  }

  # Activation mode uses only the frozen assignment record.
  if (!is_null(period) || !is_null(subround)) {
    check_activation_mode_arguments(
      frame = frame,
      stages = stages,
      nsim_supplied = !missing(nsim),
      seed_supplied = !missing(seed)
    )
    return(activation_joint_expectation(
      x,
      list(period = period, subround = subround)
    ))
  }

  if (
    length(nsim) != 1L ||
      !is_integerish_numeric(nsim) ||
      nsim < 1 ||
      nsim > .Machine$integer.max
  ) {
    abort_samplyr(
      "{.arg nsim} must be a single positive integer.",
      class = "samplyr_error_joint_argument"
    )
  }
  nsim <- as.integer(round(nsim))

  if (
    length(seed) != 1L ||
      !is_integerish_numeric(seed) ||
      is.na(seed) ||
      abs(seed) > .Machine$integer.max
  ) {
    abort_samplyr(
      "{.arg seed} must be a single integer.",
      class = "samplyr_error_joint_argument"
    )
  }
  seed <- as.integer(round(seed))

  digest <- NULL
  if (is_null(frame)) {
    digest <- get_frame_digest(drawn_from)
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "No {.arg frame} was supplied and this sample carries no
           frame digest to compute from.",
          "i" = "Pass the original frame, or re-execute with
                 {.code frame_digest = \"summary\"} (the default) to
                 record one."
        ),
        class = "samplyr_error_no_digest"
      )
    }
    if (identical(digest$status, "invalidated")) {
      abort_samplyr(
        c(
          "The frame digest on this sample is invalidated, so the
           frame-free computation would describe a sample that no
           longer exists.",
          "i" = "Pass the original frame instead."
        ),
        class = "samplyr_error_digest_invalidated"
      )
    }
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  n_stages <- length(stages_executed)

  frames <- NULL
  if (!is_null(frame)) {
    frames <- normalize_joint_frames(x, frame, stages_executed)
  }

  stages_requested <- if (is_null(stages)) {
    stages_executed
  } else {
    normalize_stage_selector(stages, stages_executed, what = "executed stages")
  }

  # Refuse a frame other than the executed one before any matrix.
  if (!is_null(frames)) {
    check_joint_frame(x, frames, design, stages_executed, stages_requested)
  }
  # The rows the export gives survey, with the zero row of each primary unit
  # left empty, so the matrices line up with them.
  rows <- export_rows(x, design, stages_executed, notify = FALSE)

  result <- vector("list", max(stages_executed))
  names(result) <- paste0("stage_", seq_along(result))

  # Chromy and registered WR methods can simulate, so the whole loop is
  # seeded. Multinomial and systematic minimum replacement are analytic.
  result <- withr::with_seed(seed, {
    for (stage_idx in stages_requested) {
      stage_spec <- design$stages[[stage_idx]]
      draw_spec <- stage_spec$draw_spec
      method <- draw_spec$method

      if (!is_null(draw_spec$bounds) || !is_null(draw_spec$spread)) {
        abort_samplyr(
          c(
            "Joint inclusion probabilities are unavailable for method {.val {method}} with its declared constraints.",
            "i" = "Controlled count bounds and spatial spreading alter pairwise selection behavior beyond the available approximation."
          ),
          class = "samplyr_error_joint_method_unsupported"
        )
      }

      check_registered_joint(draw_spec)

      if (draws_one_per_zone(draw_spec)) {
        abort_samplyr(
          c(
            "Joint inclusion probabilities are not computed for a stage that draws one PSU per zone.",
            "i" = "Two PSUs of one zone are never drawn together, so no unbiased variance estimator can use the matrix. The Sen-Yates-Grundy form is zero for the remainder.",
            "i" = "The default {.fn as_svydesign} export collapses the zones in the plan's variance groups instead."
          ),
          class = "samplyr_error_joint_method_unsupported"
        )
      }
      if (!is_null(draw_spec$certainty_plan$n_psu_per_zone) && is_null(frame)) {
        abort_samplyr(
          c(
            "The frame digest cannot give the joint probabilities of a stage that draws a certainty plan's zones.",
            "i" = "It identifies the selected PSUs only, and a zone's joint probabilities depend on all of its PSUs.",
            "i" = "Pass the original {.arg frame}."
          ),
          class = "samplyr_error_digest_unavailable"
        )
      }

      if (stage_spec$draw_spec$method %in% balanced_wr_methods) {
        abort_samplyr(
          c(
            "Joint expected hits are unavailable for method
             {.val {stage_spec$draw_spec$method}}.",
            "i" = "The balanced draw with replacement has no known joint
                   expected hits."
          ),
          class = "samplyr_error_joint_method_unsupported"
        )
      }
      if (!stage_has_joint_matrix(stage_spec$draw_spec)) {
        next
      }

      # `[<-` with list() keeps a NULL result, which `[[<-` would delete.
      stage_rows <- stage_unit_rows(rows, stage_idx)
      # sondage warns pool by pool when the high-entropy approximation
      # misses the fixed-size identity. The stage reports it once.
      defects <- numeric(0)
      result[stage_idx] <- list(drop_joint_first_moments(
        withCallingHandlers(
          if (is_null(frame)) {
            compute_stage_jip_digest(
              digest,
              design,
              stage_idx,
              x,
              nsim,
              rows = stage_rows
            )
          } else {
            compute_stage_jip(
              x,
              frames[[match(stage_idx, stages_executed)]],
              design,
              stage_idx,
              stages_executed,
              nsim,
              rows = stage_rows
            )
          },
          sondage_warning_high_entropy_defect = function(w) {
            defects <<- c(defects, w$defect %||% NA_real_)
            invokeRestart("muffleWarning")
          }
        )
      ))
      warn_joint_approximation(stage_idx, method, defects)
    }
    result
  })

  result
}

#' One warning for a stage whose approximate joint probabilities are poor
#'
#' @param defects The largest gap, per pool that sondage flagged, between
#'   a row sum of the approximate matrix and what a fixed size gives it.
#' @noRd
warn_joint_approximation <- function(
  stage,
  method,
  defects,
  call = caller_env()
) {
  if (length(defects) == 0L) {
    return(invisible(NULL))
  }
  worst <- if (all(is.na(defects))) {
    NULL
  } else {
    paste0("The largest gap is ", signif(max(defects, na.rm = TRUE), 3), ".")
  }
  cli_warn(
    c(
      "The joint inclusion probabilities of stage {stage}, drawn with
       {.val {method}}, are a poor approximation in {length(defects)} of
       its selection pools.",
      "x" = "The high-entropy approximation misses the identity of a fixed
             size, in which a unit's joint probabilities with the others
             sum to (n - 1) times its own. {worst}",
      "i" = "It degrades as inclusion probabilities grow. {.val pps_cps}
             and {.val pps_sampford} have exact joint probabilities."
    ),
    class = "samplyr_warning_joint_approximation",
    call = call
  )
}

#' Refuse a registered method that cannot supply its joint probabilities
#'
#' sondage computes them only through the method's `joint_fn`, and stops with
#' an untyped error for a method registered without one or not registered in
#' this session.
#' @noRd
check_registered_joint <- function(draw_spec, call = caller_env()) {
  if (is_null(draw_spec$method_type)) {
    return(invisible(NULL))
  }
  method <- draw_spec$method
  spec <- custom_method_spec(method)
  if (is_null(spec)) {
    abort_samplyr(
      c(
        "Method {.val {method}} is not registered in this session.",
        "i" = "Register it with {.fn sondage::register_method} to compute its joint probabilities."
      ),
      class = "samplyr_error_unknown_method",
      call = call
    )
  }
  if (is_null(spec$joint_fn)) {
    quantity <- if (identical(spec$type, "wr")) {
      "Joint expected hits are"
    } else {
      "Joint inclusion probabilities are"
    }
    abort_samplyr(
      c(
        "{quantity} unavailable for method {.val {method}}.",
        "i" = "It was registered without {.arg joint_fn}. Register it again with one to supply them."
      ),
      class = "samplyr_error_joint_method_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' Does joint_expectation() compute a matrix for this stage?
#'
#' A method with joint probabilities of its own, or a registered one, whose
#' `joint_fn` gives them. Other stages are returned as `NULL`.
#' @noRd
stage_has_joint_matrix <- function(draw_spec) {
  draw_spec$method %in% jip_methods || !is_null(draw_spec$method_type)
}

#' Methods whose joint probabilities depend on the order of the pool
#'
#' Registered custom methods are counted among them, since samplyr cannot
#' know how they use the order.
#' @noRd
joint_order_dependent <- function(draw_spec) {
  draw_spec$method %in%
    c(systematic_methods, "pps_chromy") ||
    !is_null(draw_spec$method_type)
}

#' Refuse a frame that is not the one the sample was drawn from
#'
#' The frame path recomputes every pool from the frame it is given, so a
#' different frame gives the joint probabilities of a selection that did not
#' happen. The digest recorded at execution is the reference.
#'
#' Its fingerprint is taken over the design's columns in row order, so it
#' also changes when rows are reordered or a column changes type, as after a
#' round trip through a file or a database. When it differs, the frame is
#' accepted if every pool keeps its size and its selection chances, which is
#' what an order-free method's matrix depends on. An order-dependent method
#' is refused on any difference: its matrix is that of the order, which
#' neither record can confirm. Without a digest there is nothing to compare
#' against, which is said and not refused.
#' @noRd
check_joint_frame <- function(
  x,
  frames,
  design,
  stages_executed,
  stages_requested,
  call = caller_env()
) {
  digest <- get_frame_digest(x)
  if (is_null(digest)) {
    cli_warn(
      c(
        "The frame could not be checked against the one the sample was
         drawn from.",
        "i" = "The sample carries no frame digest
               ({.code frame_digest = \"none\"}). The joint probabilities
               are those of the frame as supplied."
      ),
      class = "samplyr_warning_joint_frame_unverified",
      call = call
    )
    return(invisible(NULL))
  }

  stage_ids <- vapply(digest$stages, function(st) st$stage_id, integer(1))
  refs <- vapply(digest$stages, function(st) st$frame_ref, integer(1))
  for (ref in unique(refs[stage_ids %in% stages_requested])) {
    stages <- intersect(stage_ids[refs == ref], stages_requested)
    frame <- frames[[match(stages[1], stages_executed)]]
    problem <- frame_record_problem(
      digest$frames[[ref]],
      frame,
      differs = function() {
        joint_frame_difference(digest, design, frame, ref, stages)
      }
    )
    if (!is_null(problem)) {
      abort_samplyr(
        c(
          "This frame is not the one the sample was drawn from.",
          "x" = problem,
          "i" = "Pass the frame {.fn execute} used, in its original row
                 order, or omit {.arg frame} to use the digest. To preview
                 chances on another frame, use
                 {.fn exante_expectation} or {.fn frame_summary}."
        ),
        class = "samplyr_error_joint_frame_mismatch",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' How a frame departs from the record a digest keeps of it, or NULL
#'
#' Missing design columns, another row count, then another fingerprint of
#' the design columns, which also moves with the row order and the column
#' types. `differs` gives the problem a different fingerprint amounts to,
#' or NULL when the caller can still use the frame.
#' @noRd
frame_record_problem <- function(rec, frame, differs) {
  role_cols <- unique(rec$roles$column)
  missing <- setdiff(role_cols, names(frame))
  if (length(missing) > 0) {
    return(cli::format_inline(
      "Design column{?s} {.val {missing}} {?is/are} missing."
    ))
  }
  if (!is_null(rec$n_rows) && rec$n_rows != nrow(frame)) {
    return(cli::format_inline(
      "It has {nrow(frame)} row{?s} where the sample was drawn from
       {rec$n_rows}."
    ))
  }
  if (
    !is_null(rec$fingerprint_roles) &&
      !identical(
        rec$fingerprint_roles,
        frame_content_hash(frame, columns = role_cols)
      )
  ) {
    return(differs())
  }
  NULL
}

#' Why a frame whose fingerprint differs cannot be used, or NULL when it can
#'
#' `order_matters = FALSE` skips the row-order rule, for a reader of
#' first-order chances only.
#' @noRd
joint_frame_difference <- function(
  digest,
  design,
  frame,
  ref,
  stages,
  order_matters = TRUE
) {
  if (!identical(ref, 1L)) {
    return(paste(
      "Its design columns differ from the recorded register, and pools of a",
      "separately supplied register cannot be compared."
    ))
  }
  parts <- digest_frame_drift(digest, design, frame, parts = TRUE)
  if (length(parts$pool_diffs) > 0) {
    return("Its pools differ in size from the ones the sample was drawn from.")
  }
  chance <- parts$chance
  if (is_null(chance) || chance$n_compared == 0L) {
    return("Its design columns differ and its pools could not be compared.")
  }
  if (length(chance$diffs) > 0) {
    return(paste(
      "Its selection chances differ from the ones the sample was drawn",
      "with, so a design value changed."
    ))
  }
  if (!order_matters) {
    return(NULL)
  }
  # Only a stage given a matrix depends on the row order here.
  stages <- Filter(
    function(i) {
      stage_has_joint_matrix(design$stages[[i]]$draw_spec)
    },
    stages
  )
  ordered <- vapply(
    stages,
    function(i) joint_order_dependent(design$stages[[i]]$draw_spec),
    logical(1)
  )
  if (any(ordered)) {
    return(cli::format_inline(
      "Its design columns differ, and stage{?s} {stages[ordered]} use{?s/}
       an order-dependent method whose joint probabilities are those of the
       row order."
    ))
  }
  NULL
}

#' Resolve the frame each executed stage was drawn from
#'
#' A data frame is the shared frame every stage used. A list is the ordered
#' registers, matched to stages the way `execute()` matched them. The frame
#' mode the sample recorded is what makes a wrong shape reportable: a single
#' lower register offered for a multi-register sample holds no rows for the
#' population an upper stage selected from, and would otherwise produce a
#' plausible matrix computed from the wrong pool.
#' @noRd
normalize_joint_frames <- function(
  x,
  frame,
  stages_executed,
  call = caller_env()
) {
  record <- get_frame_schedule(x)
  n_stages <- length(stages_executed)

  # Normalize frame shape with the shared grammar.
  supplied <- normalize_frame_input(frame, call = call)
  frame <- if (supplied$n_supplied == 1L) supplied$frames[[1]] else frame

  if (is.data.frame(frame)) {
    if (identical(record$mode, "separate_frames")) {
      abort_samplyr(
        c(
          "This sample was drawn from {record$n_supplied} separately supplied
           frames, so one frame cannot describe it.",
          "x" = "A register for one stage holds no rows for the population an
                 earlier stage selected from.",
          "i" = "Pass the ordered list of the original frames, or omit
                 {.arg frame} to use the recorded frame digest."
        ),
        class = "samplyr_error_frame_count",
        call = call
      )
    }
    return(rep(list(frame), n_stages))
  }

  if (length(frame) != n_stages) {
    abort_samplyr(
      c(
        "This sample executed {n_stages} stage{?s} but {length(frame)}
         frame{?s} {?was/were} supplied.",
        "i" = "Supply one frame covering every stage, or the frames originally
               given to {.fn execute}, in the same order."
      ),
      class = "samplyr_error_frame_count",
      call = call
    )
  }
  frame
}

#' Compute one stage's sampled joint matrix from the frame digest
#'
#' The digest records, per selection pool, the exact resolved chance
#' vector and the selected positions, which is everything the joint
#' computation needs: no frame access, no allocation replay. Pools are
#' independent selections, so cross-pool entries of the stage matrix are
#' products of the marginals. The covariance is block-diagonal over pools.
#' The joint matrix itself is not.
#'
#' Row order matches first appearance in the sample. The sample rows
#' themselves say where each selection appears (the verified
#' sample_row locator for element stages, the selected ancestry keys
#' matched against the sample columns for cluster stages). Blocks are
#' assembled pool by pool, then rows are ordered by that sample rank.
#'
#' Refuses summarized chance representations rather than turning them
#' into apparently exact joint probabilities.
#' @noRd
compute_stage_jip_digest <- function(
  digest,
  design,
  stage_idx,
  x,
  nsim = 10000L,
  rows = as.data.frame(x)
) {
  rlang::local_error_call(caller_env())
  stage_ids <- vapply(digest$stages, function(s) s$stage_id, integer(1))
  pos <- match(stage_idx, stage_ids)
  # A sample's digest covers every stage it executed.
  if (is.na(pos)) {
    abort_samplyr(
      "Internal error: the frame digest does not cover stage {stage_idx}.",
      class = "samplyr_error_internal",
      call = NULL
    )
  }
  st <- digest$stages[[pos]]
  draw_spec <- design$stages[[stage_idx]]$draw_spec

  if (!st$storage %in% c("units", "constant")) {
    abort_samplyr(
      c(
        "Stage {stage_idx}'s chances were stored as a summarized
         distribution, which cannot yield exact joint
         expectations.",
        "i" = "Re-execute with {.code frame_digest = \"full\"} to keep
               exact per-unit chances, or pass the original
               {.arg frame}."
      ),
      class = "samplyr_error_digest_summarized"
    )
  }

  sel <- st$selected
  if (is_null(sel) || nrow(sel) == 0) {
    return(NULL)
  }
  if ("replicate" %in% names(sel) && ".replicate" %in% names(x)) {
    sel <- sel[sel$replicate %in% unique(x$.replicate), , drop = FALSE]
    if (nrow(sel) == 0) {
      return(NULL)
    }
  }
  pools <- st$pools

  # Rank occurrences by current sample row, ancestry key, or trace order.
  sel$.rank <- seq_len(nrow(sel))
  if (identical(st$unit_level, "element") && "sample_row" %in% names(sel)) {
    sample_ids <- rows[[".sample_id"]]
    if (!is_null(sample_ids) && length(sample_ids) > 0L && !anyNA(sample_ids)) {
      if ("replicate" %in% names(sel) && ".replicate" %in% names(x)) {
        sample_ids <- sample_ids - replicate_sample_id_offset(x)
      }
      rank <- match(sel$sample_row, sample_ids)
      sel$.rank <- if (!anyNA(rank)) rank else sel$sample_row
    } else {
      sel$.rank <- sel$sample_row
    }
  } else if ("key" %in% names(sel)) {
    sample_df <- rows
    ancestor_vars <- collect_ancestor_cluster_vars(design, stage_idx)
    key_vars <- unique(c(
      ancestor_vars,
      design$stages[[stage_idx]]$clusters$vars
    ))
    if (all(key_vars %in% names(sample_df))) {
      sample_keys <- digest_path_keys(
        sample_df,
        seq_len(nrow(sample_df)),
        key_vars
      )
      prior_stage_ids <- if (stage_idx > 1L) {
        seq_len(stage_idx - 1L)
      } else {
        integer(0)
      }
      wr_ancestor_ids <- prior_stage_ids[vapply(
        prior_stage_ids,
        function(i) is_multi_hit_method(design$stages[[i]]$draw_spec),
        logical(1)
      )]
      prior_draw_cols <- intersect(
        paste0(".draw_", wr_ancestor_ids),
        names(sample_df)
      )
      block_vars <- unique(c(ancestor_vars, prior_draw_cols, st$strata))
      sample_groups <- if (length(block_vars) > 0) {
        split_row_indices(sample_df, block_vars)$indices
      } else {
        list(seq_len(nrow(sample_df)))
      }
      trace_pools <- unique(sel$pool_id)
      group_first_rows <- first_row_indices_by_group(sample_groups)
      available_groups <- rep(TRUE, length(sample_groups))
      matched_pool <- FALSE
      rows_by_pool <- split(seq_len(nrow(sel)), sel$pool_id)
      # The groups holding each key, ascending, so the groups holding all
      # of a pool's keys are their intersection.
      row_group <- rep(seq_along(sample_groups), lengths(sample_groups))
      groups_by_key <- lapply(
        split(row_group, sample_keys[unlist(sample_groups)]),
        function(g) unique(sort(g))
      )

      for (i in seq_along(trace_pools)) {
        pid <- trace_pools[[i]]
        sel_rows <- rows_by_pool[[as.character(pid)]]
        pool_keys <- unique(sel$key[sel_rows])
        candidates <- Reduce(
          intersect,
          lapply(pool_keys, function(k) groups_by_key[[k]] %||% integer(0))
        )
        pool_pos <- match(pid, pools$pool_id)
        if (
          length(candidates) > 0 &&
            "parent_occurrence" %in% names(pools) &&
            length(prior_draw_cols) > 0 &&
            !is.na(pools$parent_occurrence[[pool_pos]])
        ) {
          draw_col <- prior_draw_cols[[length(prior_draw_cols)]]
          candidates <- candidates[
            sample_df[[draw_col]][group_first_rows[candidates]] ==
              pools$parent_occurrence[[pool_pos]]
          ]
        }
        for (stratum in st$strata %||% character(0)) {
          candidates <- candidates[
            as.character(sample_df[[stratum]][
              group_first_rows[candidates]
            ]) ==
              as.character(pools[[stratum]][[pool_pos]])
          ]
        }
        unused <- candidates[available_groups[candidates]]
        group_pos <- if (length(unused) > 0) {
          unused[[1]]
        } else if (length(candidates) > 0) {
          candidates[[1]]
        } else {
          NA_integer_
        }
        if (!is.na(group_pos)) {
          available_groups[[group_pos]] <- FALSE
          sample_rows <- sample_groups[[group_pos]]
          rank <- match(sel$key[sel_rows], sample_keys[sample_rows])
          if (!anyNA(rank)) {
            sel$.rank[sel_rows] <- sample_rows[rank]
            matched_pool <- TRUE
          }
        }
      }
      if (!matched_pool && anyDuplicated(sel$key) == 0L) {
        rank <- match(sel$key, sample_keys)
        if (!anyNA(rank)) {
          sel$.rank <- rank
        }
      }
    }
  }

  sel_pools <- unique(sel$pool_id)
  pool_pos <- match(sel_pools, pools$pool_id)
  unavailable <- pools$chance_status[pool_pos] == "unavailable"
  if (any(unavailable)) {
    abort_samplyr(
      c(
        "Stage {stage_idx} has pools whose chances are recorded as
         unavailable.",
        "i" = "Pass the original {.arg frame} to compute this stage."
      ),
      class = "samplyr_error_digest_unavailable"
    )
  }

  sel_by_pool <- split(seq_len(nrow(sel)), sel$pool_id)
  units_by_pool <- if (identical(st$storage, "units")) {
    split(seq_len(nrow(st$units)), st$units$pool_id)
  }
  pool_min_rank <- vapply(
    sel_pools,
    function(pid) {
      min(sel$.rank[sel_by_pool[[as.character(pid)]]])
    },
    numeric(1)
  )
  block_order <- order(pool_min_rank)

  blocks <- lapply(sel_pools[block_order], function(pid) {
    p <- pools[match(pid, pools$pool_id), , drop = FALSE]
    in_pool <- sel[sel_by_pool[[as.character(pid)]], , drop = FALSE]
    in_pool <- in_pool[order(in_pool$.rank), , drop = FALSE]
    if (identical(st$storage, "units")) {
      u <- st$units[
        units_by_pool[[as.character(pid)]] %||% integer(0),
        ,
        drop = FALSE
      ]
      u <- u[order(u$unit_order), , drop = FALSE]
      pik <- u$chance
      certain <- u$is_certainty
      sampled_idx <- match(in_pool$unit_id, u$unit_id)
    } else {
      # Constant element storage uses pool position as unit ID.
      pik <- rep(p$chance, p$N)
      certain <- NULL
      sampled_idx <- in_pool$unit_id
    }
    # Repeated hits of a unit share one row, at its first hit.
    with_joint_rank(
      compute_jip_from_pik(
        pik = pik,
        method = draw_spec$method,
        sampled_idx = sampled_idx,
        n = if (is.na(p$n_target)) NULL else as.integer(p$n_target),
        draw_spec = draw_spec,
        nsim = nsim,
        certain = certain
      ),
      in_pool$.rank[!duplicated(sampled_idx)]
    )
  })

  order_by_joint_rank(assemble_block_diagonal(blocks))
}

#' Compute joint inclusion probabilities for a single stage
#' @noRd
compute_stage_jip <- function(
  x,
  frame,
  design,
  stage_idx,
  stages_executed,
  nsim = 10000L,
  rows = as.data.frame(x)
) {
  rlang::local_error_call(caller_env())
  stage_spec <- design$stages[[stage_idx]]
  draw_spec <- stage_spec$draw_spec

  effective_frame <- prepare_stage_frame(
    x,
    frame,
    design,
    stage_idx,
    stages_executed
  )
  strata_spec <- stage_spec$strata
  cluster_spec <- stage_spec$clusters
  strata_vars <- if (!is_null(strata_spec)) strata_spec$vars else character()
  sample_df <- rows
  # Match units on the values execution gave them, not on later edits. The
  # design's columns and samplyr's own are guarded by the integrity checks.
  changed <- sample_changed_columns(x) %||% character(0)
  changed <- changed[!is_samplyr_column(changed)]
  changed <- setdiff(
    changed,
    unlist(lapply(
      design$stages,
      function(s) unname(stage_required_vars(s))
    ))
  )
  sample_df <- sample_df[setdiff(names(sample_df), changed)]

  ancestor_vars <- collect_ancestor_cluster_vars(design, stage_idx)
  stage_pos <- match(stage_idx, stages_executed)
  prior_stage_ids <- if (stage_pos > 1L) {
    stages_executed[seq_len(stage_pos - 1L)]
  } else {
    integer(0)
  }
  wr_ancestor_ids <- prior_stage_ids[vapply(
    prior_stage_ids,
    function(i) is_multi_hit_method(design$stages[[i]]$draw_spec),
    logical(1)
  )]
  prior_draw_cols <- intersect(
    paste0(".draw_", wr_ancestor_ids),
    names(sample_df)
  )

  if (!is_null(cluster_spec)) {
    cluster_vars <- cluster_spec$vars
    frame_dedup_vars <- unique(c(ancestor_vars, cluster_vars))
    frame_keep <- unique(c(
      frame_dedup_vars,
      strata_vars,
      draw_spec$mos,
      extract_control_vars(draw_spec$control)
    ))
    effective_frame <- effective_frame |>
      select(all_of(frame_keep)) |>
      distinct(across(all_of(frame_dedup_vars)), .keep_all = TRUE)
    sample_dedup_vars <- unique(c(prior_draw_cols, frame_dedup_vars))
    sample_keep <- unique(c(
      sample_dedup_vars,
      strata_vars,
      intersect(recorded_chance_cols(stage_idx), names(sample_df))
    ))
    sample_df <- sample_df |>
      select(all_of(sample_keep)) |>
      distinct(across(all_of(sample_dedup_vars)), .keep_all = TRUE)
  }

  # Rows are the stage's units, deduplicated in first-appearance order. A
  # free name, since a user column may be called `.joint_rank`.
  rank_col <- free_column_name(sample_df, ".joint_rank")
  sample_df[[rank_col]] <- seq_len(nrow(sample_df))

  # Later stages condition independently on each parent occurrence.
  ancestor_split <- intersect(
    ancestor_vars,
    intersect(names(effective_frame), names(sample_df))
  )
  occurrence_split <- unique(c(ancestor_split, prior_draw_cols))
  if (length(occurrence_split) > 0) {
    occurrences <- split_row_indices(sample_df, occurrence_split)
    first_rows <- first_row_indices_by_group(occurrences$indices)

    frame_groups <- NULL
    frame_group_pos <- NULL
    if (length(ancestor_split) > 0) {
      frame_groups <- split_row_indices(effective_frame, ancestor_split)
      occurrence_parent_keys <- make_group_key(
        sample_df[first_rows, , drop = FALSE],
        ancestor_split
      )
      frame_group_pos <- match(occurrence_parent_keys, frame_groups$keys)
      if (anyNA(frame_group_pos)) {
        abort_samplyr(
          "Could not match a sampled parent occurrence to the frame.",
          call = NULL,
          class = "samplyr_error_internal"
        )
      }
    }

    blocks <- lapply(seq_along(occurrences$indices), function(i) {
      occurrence_frame <- if (length(ancestor_split) > 0) {
        effective_frame[
          frame_groups$indices[[frame_group_pos[[i]]]],
          ,
          drop = FALSE
        ]
      } else {
        effective_frame
      }
      compute_stage_jip_pool(
        occurrence_frame,
        sample_df[occurrences$indices[[i]], , drop = FALSE],
        strata_spec,
        draw_spec,
        cluster_spec,
        ancestor_vars,
        rank_col,
        nsim
      )
    })
    joint <- assemble_block_diagonal(blocks)
    check_frame_chances(joint, sample_df, stage_idx, draw_spec)
    return(order_by_joint_rank(joint))
  }

  joint <- compute_stage_jip_pool(
    effective_frame,
    sample_df,
    strata_spec,
    draw_spec,
    cluster_spec,
    ancestor_vars,
    rank_col,
    nsim
  )
  check_frame_chances(joint, sample_df, stage_idx, draw_spec)
  order_by_joint_rank(joint)
}

#' The columns holding the chance a stage drew each unit with
#' @noRd
recorded_chance_cols <- function(stage_idx) {
  paste0(c(".weight_", ".certainty_"), stage_idx)
}

#' Refuse a frame whose chances differ from those the sample was drawn with
#'
#' The frame matches the recorded one, but the chances computed from it can
#' still differ from the draw's when another version of samplyr or sondage drew
#' the sample, as when a chance within rounding of one became one. A tolerance
#' cannot see such a change, so each sampled unit's certainty, and for expected
#' hits its whole part, must agree, as must its chance within a relative 1e-9.
#' `joint` holds one row per sampled unit with its `rank`, the unit's first row
#' of `sample_df`.
#' @noRd
check_frame_chances <- function(
  joint,
  sample_df,
  stage_idx,
  draw_spec,
  call = caller_env()
) {
  cols <- recorded_chance_cols(stage_idx)
  rank <- attr(joint, "rank")
  if (is_null(joint) || is_null(rank) || !cols[1] %in% names(sample_df)) {
    return(invisible(NULL))
  }
  recorded <- 1 / sample_df[[cols[1]]][rank]
  computed <- attr(joint, "expected") %||% diag(joint)
  hits <- is_multi_hit_method(draw_spec)
  differs <- abs(computed - recorded) > 1e-9 * abs(recorded)
  if (hits) {
    differs <- differs |
      whole_hit_parts(computed)$whole != whole_hit_parts(recorded)$whole
  } else if (cols[2] %in% names(sample_df)) {
    certain <- sample_df[[cols[2]]][rank] %in% TRUE
    differs <- differs | is_certainty_probability(computed) != certain
  }
  if (!any(differs)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The frame gives stage {stage_idx} chances other than those the
       sample was drawn with.",
      "x" = "{sum(differs)} sampled unit{?s} would take another chance, or
             another certainty or whole part, as when another version of
             samplyr or sondage drew the sample.",
      "i" = "Omit {.arg frame} to use the chances the frame digest recorded,
             or execute the design again with this version."
    ),
    class = "samplyr_error_joint_frame_mismatch",
    call = call
  )
}

#' Joint matrix of one parent's pool (or the whole stage-1 frame)
#' @noRd
compute_stage_jip_pool <- function(
  effective_frame,
  sample_df,
  strata_spec,
  draw_spec,
  cluster_spec,
  ancestor_vars,
  rank_col,
  nsim = 10000L
) {
  if (!is_null(strata_spec)) {
    compute_stratified_jip(
      effective_frame,
      sample_df,
      strata_spec,
      draw_spec,
      cluster_spec,
      ancestor_cluster_vars = ancestor_vars,
      rank_col = rank_col,
      nsim = nsim
    )
  } else {
    n_target <- resolve_unstratified_n(effective_frame, draw_spec)
    compute_group_jip(
      effective_frame,
      sample_df,
      draw_spec,
      n_target,
      strata_vars = NULL,
      cluster_spec = cluster_spec,
      ancestor_cluster_vars = ancestor_vars,
      rank_col = rank_col,
      nsim = nsim
    )
  }
}

#' Compute joint probabilities for a stratified stage
#'
#' Replays `calculate_stratum_sizes()` against the frame to recover
#' the exact target n_h per stratum, then computes joint matrices per
#' stratum and assembles them, with cross-stratum entries at the product
#' of the marginals.
#' @noRd
compute_stratified_jip <- function(
  effective_frame,
  sample_df,
  strata_spec,
  draw_spec,
  cluster_spec,
  ancestor_cluster_vars = character(0),
  rank_col,
  nsim = 10000L
) {
  strata_vars <- strata_spec$vars

  stratum_info <- effective_frame |>
    group_by(across(all_of(strata_vars))) |>
    summarise(.N_h = n(), .groups = "drop")

  stratum_info <- calculate_stratum_sizes(stratum_info, strata_spec, draw_spec)
  n_h_lookup <- setNames(
    stratum_info$.n_h,
    make_strata_group_ids(stratum_info, strata_vars)
  )
  draw_lookup <- prepare_stratum_draw_lookup(
    draw_spec,
    strata_vars,
    effective_frame
  )

  frame_groups <- split_row_indices(effective_frame, strata_vars)
  sample_groups <- split_row_indices(sample_df, strata_vars)
  frame_group_pos <- match(sample_groups$keys, frame_groups$keys)
  if (anyNA(frame_group_pos)) {
    abort_samplyr(
      "Could not match a sampled stratum to the frame.",
      call = NULL,
      class = "samplyr_error_internal"
    )
  }

  block_matrices <- lapply(seq_along(sample_groups$indices), function(i) {
    stratum_id <- sample_groups$keys[[i]]
    frame_rows <- frame_groups$indices[[frame_group_pos[[i]]]]
    group_frame <- effective_frame[frame_rows, , drop = FALSE]
    group_sample <- sample_df[sample_groups$indices[[i]], , drop = FALSE]

    n_h <- n_h_lookup[[stratum_id]]
    if (is_null(n_h) || is.na(n_h)) {
      abort_samplyr(
        "Could not resolve target stratum sample size while computing joint probabilities.",
        call = NULL,
        class = "samplyr_error_internal"
      )
    }

    keys <- group_frame[1, strata_vars, drop = FALSE]
    stratum_draw_spec <- resolve_stratum_draw_spec(
      draw_spec,
      keys,
      strata_vars,
      stratum_key = stratum_id,
      lookup = draw_lookup
    )

    compute_group_jip(
      group_frame,
      group_sample,
      stratum_draw_spec,
      n_h,
      strata_vars = NULL,
      cluster_spec,
      ancestor_cluster_vars = ancestor_cluster_vars,
      rank_col = rank_col,
      nsim = nsim
    )
  })

  assemble_block_diagonal(block_matrices)
}

#' Build stable stratum IDs for grouped joins/splits
#' @noRd
make_strata_group_ids <- function(data, strata_vars) {
  if (nrow(data) == 0L) {
    return(character())
  }
  make_group_key(data, strata_vars)
}

#' Resolve target sample size for an unstratified stage
#' @noRd
resolve_unstratified_n <- function(frame, draw_spec) {
  N <- nrow(frame)

  if (!is_null(draw_spec$n)) {
    n_val <- if (is_random_size_method(draw_spec)) {
      as.double(draw_spec$n)
    } else {
      as.integer(draw_spec$n)
    }
    is_wr <- draw_spec$method %in%
      c(pps_wr_methods, balanced_wr_methods) ||
      identical(draw_spec$method_type, "wr")
    return(if (is_wr) n_val else min(n_val, N))
  }

  if (!is_null(draw_spec$frac)) {
    frac <- draw_spec$frac
    if (is.numeric(frac) && length(frac) == 1) {
      return(frac_pool_size(N, frac, draw_spec))
    }
  }

  abort_samplyr(
    "Cannot determine target sample size for unstratified stage.",
    call = NULL,
    class = "samplyr_error_internal"
  )
}

#' Prepare the effective frame for a given stage
#'
#' Stage 1: the frame as supplied.
#' Stage k: that stage's frame restricted to the units its parent selected,
#' through the same transition `execute()` used. A read-only reconstruction:
#' the linkage is recomputed from the realized sample, nothing is drawn. Going
#' through `link_stage_frame()` is what lets a normalized register work here,
#' since it also carries forward the upper-stage strata the register omits.
#' @noRd
prepare_stage_frame <- function(
  x,
  frame,
  design,
  stage_idx,
  stages_executed
) {
  pos <- match(stage_idx, stages_executed)
  if (pos == 1L) {
    return(frame)
  }

  # Legacy designs without parent units require one shared frame.
  if (is_null(design$stages[[stages_executed[pos - 1L]]]$clusters)) {
    return(frame)
  }

  link_stage_frame(
    frame,
    as.data.frame(x),
    design,
    stage_idx,
    frame_index = pos,
    call = NULL
  )$frame
}

#' Compute joint inclusion probabilities within a single group
#' (one stratum, or one parent cluster, or the whole frame)
#' @noRd
compute_group_jip <- function(
  group_frame,
  sample_df,
  draw_spec,
  n_target,
  strata_vars,
  cluster_spec,
  ancestor_cluster_vars = character(0),
  rank_col,
  nsim = 10000L
) {
  # Order-dependent methods ran on the pool sorted by `control`.
  perm <- selection_order(group_frame, draw_spec)
  if (!is_null(perm)) {
    group_frame <- group_frame[perm, , drop = FALSE]
  }
  sampled_idx <- match_sampled_units(
    group_frame,
    sample_df,
    strata_vars,
    cluster_spec,
    ancestor_cluster_vars = ancestor_cluster_vars,
    rank_col = rank_col
  )

  if (length(sampled_idx) == 0) {
    return(NULL)
  }

  with_joint_rank(
    compute_joint_matrix(
      frame = group_frame,
      n = n_target,
      draw_spec = draw_spec,
      sampled_idx = as.vector(sampled_idx),
      nsim = nsim
    ),
    attr(sampled_idx, "rank")
  )
}

#' Compute the sampled joint matrix for one group
#'
#' Reconstructs first-order quantities on the full group, then requests
#' sampled-only second-order expectations from `sondage`.
#' @noRd
compute_joint_matrix <- function(
  frame,
  n,
  draw_spec,
  sampled_idx,
  nsim = 10000L
) {
  method <- draw_spec$method
  mos_var <- draw_spec$mos
  N <- nrow(frame)

  if (!is_null(mos_var)) {
    mos_vals <- frame[[mos_var]]
    if (sum(mos_vals) <= 0) {
      abort_samplyr(
        c(
          "Cannot compute joint expectations: sum of MOS variable {.var {mos_var}} is zero.",
          "i" = "At least one unit must have a positive measure of size."
        ),
        call = NULL,
        class = "samplyr_error_mos_zero_sum"
      )
    }
  } else {
    mos_vals <- NULL
  }

  is_wr <- method %in% pps_wr_methods || identical(draw_spec$method_type, "wr")
  if (is_wr && has_certainty_rule(draw_spec)) {
    cert <- identify_certainty(
      mos_vals = mos_vals,
      n = n,
      certainty_size = draw_spec$certainty_size,
      certainty_prop = draw_spec$certainty_prop
    )
    pik <- numeric(N)
    pik[cert$certainty_idx] <- 1
    n_rest <- max(cert$n_remaining, 0)
    if (n_rest > 0 && length(cert$remaining_idx) > 0) {
      pik[cert$remaining_idx] <- mos_chances(
        mos_vals[cert$remaining_idx],
        n_rest,
        draw_spec
      )$pik
    }
    return(assemble_jeh_with_certainty(
      pik,
      cert$certainty_idx,
      n_rest,
      method,
      sampled_idx,
      nsim
    ))
  }
  if (is_wr) {
    pik <- mos_chances(mos_vals, n, draw_spec)$pik
    return(compute_jeh_by_method(pik, n, method, sampled_idx, nsim))
  }

  # The digest's own computation, so the frame path matches selection.
  pool <- certainty_pool_rows(draw_spec, frame)
  pool_spec <- draw_spec
  pool_spec$n <- as.double(n)
  pik <- tryCatch(
    resolve_pool_chance(
      pool_spec,
      mos_vals,
      N,
      pool$forced_idx,
      pool$zone
    )$chance,
    # Both refusals fire before a sample can exist.
    error = function(e) {
      abort_samplyr(
        c(
          "Internal error: the stage's chances could not be resolved.",
          "x" = conditionMessage(e)
        ),
        class = "samplyr_error_internal",
        call = NULL
      )
    }
  )
  if (!is_null(pool$zone)) {
    return(assemble_jip_zoned(pik, pool$zone, method, sampled_idx, draw_spec))
  }
  compute_jip_from_pik(
    pik,
    method,
    sampled_idx,
    draw_spec = draw_spec,
    nsim = nsim
  )
}

#' Compute sampled joint matrix from first-order probabilities/hits
#' @noRd
compute_jip_from_pik <- function(
  pik,
  method,
  sampled_idx,
  n = NULL,
  draw_spec = NULL,
  nsim = 10000L,
  certain = NULL
) {
  sampled_idx <- as.integer(sampled_idx)

  is_wr <- method %in% pps_wr_methods || identical(draw_spec$method_type, "wr")
  if (is_wr) {
    if (is_null(n)) {
      abort_samplyr(
        "Internal error: {.arg n} must be provided for WR/PMR methods.",
        call = NULL,
        class = "samplyr_error_internal"
      )
    }
    # Certainty units are named, since an expected hit of one is no
    # certainty.
    cert_idx <- which(!is.na(certain) & certain)
    if (length(cert_idx) > 0L) {
      return(assemble_jeh_with_certainty(
        pik,
        cert_idx,
        n - length(cert_idx),
        method,
        sampled_idx,
        nsim
      ))
    }
    return(compute_jeh_by_method(pik, n, method, sampled_idx, nsim))
  }

  cert_idx <- which(is_certainty_probability(pik))

  if (length(cert_idx) == 0) {
    return(compute_jip_by_method(pik, method, sampled_idx))
  }

  assemble_jip_with_certainty(
    pik,
    cert_idx,
    method,
    sampled_idx,
    draw_spec = draw_spec
  )
}

#' Joint inclusion probabilities of the sampled units, in their order
#'
#' A Brewer matrix carries `exact`, one flag per row, for the variance code.
#' @noRd
compute_jip_by_method <- function(pik, method, sampled_idx) {
  jip <- unname(sondage::joint_inclusion_prob(
    pik,
    method = sondage_method_name(method),
    sample = as.integer(sampled_idx)
  ))
  if (identical(method, "pps_brewer")) {
    attr(jip, "exact") <- rep(brewer_joint_is_exact(pik), nrow(jip))
  }
  jip
}

#' Whether sondage returns Brewer's exact joint probabilities for `pik`
#'
#' The rule of `sondage::method_spec()`, read on the vector given to
#' sondage: two draws, or a pool small enough to enumerate. sondage states
#' that later versions only widen the rule, so a matrix this calls exact is
#' exact under them too.
#' @noRd
brewer_joint_is_exact <- function(pik) {
  live <- pik > 0 & pik < 1
  m <- sum(live)
  n <- round(sum(pik[live]))
  n == 2 || (n >= 3 && m * sum(choose(m, 0:(n - 1))) <= 20 * 2^20)
}

#' Whether stage matrices keep the `exact` flags of their rows
#'
#' The variance code sets it while it reads a stage's matrix, through
#' `local_joint_exact_flags()`. A user's matrix never carries the flags.
#' @noRd
joint_flags <- new.env(parent = emptyenv())
joint_flags$keep_exact <- FALSE

#' Keep the `exact` flags of joint matrices until `frame` exits
#' @noRd
local_joint_exact_flags <- function(frame = caller_env()) {
  old <- joint_flags$keep_exact
  joint_flags$keep_exact <- TRUE
  withr::defer(joint_flags$keep_exact <- old, envir = frame)
  invisible(NULL)
}

#' Joint expected hits of the distinct sampled units, in first-appearance
#' order
#'
#' The draw normalizes by sum(pik), and systematic_mr splits n * prob into
#' whole and fractional hits, so the matrix must see the draw's vector.
#' @noRd
compute_jeh_by_method <- function(pik, n, method, sampled_idx, nsim = 10000L) {
  sampled_distinct <- unique(as.integer(sampled_idx))
  hits <- n * pik / sum(pik)
  args <- list(
    hits,
    method = sondage_method_name(method),
    sample = sampled_distinct
  )
  if (joint_reads_nsim(method)) {
    args$nsim <- nsim
  }
  jeh <- unname(do.call(sondage::joint_expected_hits, args))
  # The diagonal holds E(n_i^2), so the blocks of other pools need E(n_i).
  attr(jeh, "expected") <- hits[sampled_distinct]
  jeh
}

#' Assemble joint expected hits separating certainty from drawn units
#'
#' A certainty unit is taken once, so its hit count is 1 whatever the draw:
#'   E(n_i n_j) = 1        if both i and j are certainty
#'   E(n_i n_j) = E(n_j)   if only i is certainty
#' The other units are drawn with `n_rest` hits over their own sizes, which
#' give the remaining block. `pik` holds 1 for certainty units and the
#' remaining units' expected hits, in pool order.
#' @noRd
assemble_jeh_with_certainty <- function(
  pik,
  cert_idx,
  n_rest,
  method,
  sampled_idx,
  nsim = 10000L
) {
  sampled <- unique(as.integer(sampled_idx))
  if (length(sampled) == 0L) {
    return(NULL)
  }
  rest_idx <- setdiff(seq_along(pik), cert_idx)
  is_cert <- sampled %in% cert_idx
  expected <- pik[sampled]
  result <- outer(expected, expected)
  result[is_cert, is_cert] <- 1
  rest_pos <- which(!is_cert)
  if (length(rest_pos) > 0L) {
    block <- compute_jeh_by_method(
      pik[rest_idx],
      n_rest,
      method,
      match(sampled[rest_pos], rest_idx),
      nsim
    )
    result[rest_pos, rest_pos] <- block
  }
  attr(result, "expected") <- expected
  result
}

#' Assemble joint matrix separating certainty from stochastic units
#'
#' Certainty units (pi_i = 1) are always in the sample, so their
#' joint probabilities are known without approximation:
#'   pi_ij = 1        if both i and j are certainty
#'   pi_ij = pi_j     if only i is certainty
#' The stochastic part is computed from the reduced pi vector.
#' @noRd
assemble_jip_with_certainty <- function(
  pik,
  cert_idx,
  method,
  sampled_idx,
  draw_spec = NULL
) {
  N <- length(pik)
  non_cert_idx <- setdiff(seq_len(N), cert_idx)
  sampled_idx <- as.integer(sampled_idx)
  n_sampled <- length(sampled_idx)

  if (n_sampled == 0L) {
    return(NULL)
  }

  is_cert_sample <- sampled_idx %in% cert_idx
  result <- matrix(0, nrow = n_sampled, ncol = n_sampled)

  cert_pos <- which(is_cert_sample)
  non_cert_pos <- which(!is_cert_sample)
  sampled_non_cert_idx <- sampled_idx[non_cert_pos]

  if (length(cert_pos) > 0) {
    result[cert_pos, cert_pos] <- 1
  }

  if (length(cert_pos) > 0 && length(non_cert_pos) > 0) {
    non_cert_pik <- pik[sampled_non_cert_idx]
    result[cert_pos, non_cert_pos] <- rep(
      non_cert_pik,
      each = length(cert_pos)
    )
    result[non_cert_pos, cert_pos] <- rep(
      non_cert_pik,
      times = length(cert_pos)
    )
  }

  if (length(non_cert_pos) > 1) {
    sampled_non_cert_reduced <- match(sampled_non_cert_idx, non_cert_idx)
    jip_reduced <- compute_jip_by_method(
      pik = pik[non_cert_idx],
      method = method,
      sampled_idx = sampled_non_cert_reduced
    )
    result[non_cert_pos, non_cert_pos] <- jip_reduced
  } else if (length(non_cert_pos) == 1) {
    result[non_cert_pos, non_cert_pos] <- pik[sampled_non_cert_idx]
  }
  if (identical(method, "pps_brewer")) {
    # A certainty unit's pairs are exact, and so is a lone draw.
    exact <- rep(TRUE, n_sampled)
    if (length(non_cert_pos) > 1) {
      exact[non_cert_pos] <- attr(jip_reduced, "exact")
    }
    attr(result, "exact") <- exact
  }

  result
}

#' Assemble the sampled joint matrix of a pool drawn zone by zone
#'
#' Each zone is a draw of its own, independent of the others. Two units of
#' one zone take the method's joint probability computed on that zone alone,
#' units of different zones the product of their chances, and a certainty
#' unit the other unit's chance. `zone` is NA for certainty units.
#' @noRd
assemble_jip_zoned <- function(
  pik,
  zone,
  method,
  sampled_idx,
  draw_spec = NULL
) {
  sampled_idx <- as.integer(sampled_idx)
  if (length(sampled_idx) == 0L) {
    return(NULL)
  }
  p <- pik[sampled_idx]
  result <- outer(p, p)
  diag(result) <- p
  sampled_zone <- zone[sampled_idx]
  for (z in unique(sampled_zone[!is.na(sampled_zone)])) {
    pos <- which(sampled_zone %in% z)
    if (length(pos) < 2L) {
      next
    }
    units <- which(zone %in% z)
    result[pos, pos] <- compute_jip_by_method(
      pik = pik[units],
      method = method,
      sampled_idx = match(sampled_idx[pos], units)
    )
  }
  result
}

#' Match sampled units to their positions in the frame
#' @noRd
match_sampled_units <- function(
  group_frame,
  sample_df,
  strata_vars,
  cluster_spec,
  ancestor_cluster_vars = character(0),
  rank_col
) {
  if (!is_null(cluster_spec)) {
    match_vars <- unique(c(ancestor_cluster_vars, cluster_spec$vars))
  } else {
    # samplyr's own columns, not every dotted name: `.id` can be the key.
    shared <- intersect(names(group_frame), names(sample_df))
    match_vars <- setdiff(shared[!is_samplyr_column(shared)], rank_col)
  }

  if (length(match_vars) == 0) {
    abort_samplyr(
      "No shared columns to match sampled units to frame.",
      call = NULL,
      class = "samplyr_error_joint_frame_key"
    )
  }

  group_sample <- sample_df
  if (!is_null(strata_vars)) {
    strata_keys <- group_frame |>
      distinct(across(all_of(strata_vars)))
    group_sample <- group_sample |>
      semi_join(strata_keys, by = strata_vars)
  }

  if (!is_null(cluster_spec) && length(match_vars) == 1L) {
    key_var <- match_vars[[1]]
    frame_key <- group_frame[[key_var]]
    if (is.factor(frame_key)) {
      frame_key <- as.character(frame_key)
    }
    if (anyDuplicated(frame_key) > 0L) {
      n_unique <- dplyr::n_distinct(frame_key)
      abort_samplyr(
        c(
          "Frame rows are not uniquely identified by columns {.val {match_vars}}.",
          "i" = "Found {nrow(group_frame)} rows but only {n_unique} unique key combinations.",
          "i" = "Ensure the frame has a column (or combination) that uniquely identifies each unit."
        ),
        call = NULL,
        class = "samplyr_error_joint_frame_key"
      )
    }

    sample_key <- group_sample[[key_var]]
    if (is.factor(sample_key)) {
      sample_key <- as.character(sample_key)
    }
    first <- !duplicated(sample_key)
    sampled_idx <- match(sample_key[first], frame_key)
    refuse_unmatched_units(sum(is.na(sampled_idx)), match_vars)
    return(structure(
      sampled_idx,
      rank = group_sample[[rank_col]][first]
    ))
  }

  frame_cols <- vctrs::new_data_frame(
    .subset(group_frame, match_vars),
    n = nrow(group_frame)
  )
  n_unique <- vctrs::vec_unique_count(frame_cols)
  if (n_unique != nrow(group_frame)) {
    abort_samplyr(
      c(
        "Frame rows are not uniquely identified by columns {.val {match_vars}}.",
        "i" = "Found {nrow(group_frame)} rows but only {n_unique} unique key combinations.",
        "i" = "Ensure the frame has a column (or combination) that uniquely identifies each unit."
      ),
      call = NULL,
      class = "samplyr_error_joint_frame_key"
    )
  }

  # Keys of one type on both sides match as the join below does.
  sample_cols <- vctrs::new_data_frame(
    .subset(group_sample, match_vars),
    n = nrow(group_sample)
  )
  if (
    identical(
      lapply(sample_cols, vctrs::vec_ptype),
      lapply(frame_cols, vctrs::vec_ptype)
    )
  ) {
    first <- vctrs::vec_unique_loc(sample_cols)
    sampled_idx <- vctrs::vec_match(
      vctrs::vec_slice(sample_cols, first),
      frame_cols
    )
    refuse_unmatched_units(sum(is.na(sampled_idx)), match_vars)
    return(structure(
      sampled_idx,
      rank = vctrs::vec_slice(group_sample[[rank_col]], first)
    ))
  }

  frame_keys <- group_frame |>
    select(all_of(match_vars))
  sample_keys <- group_sample |>
    select(all_of(c(match_vars, rank_col))) |>
    distinct(across(all_of(match_vars)), .keep_all = TRUE)

  # Row counters under names no key column uses.
  sample_row <- free_name(c(match_vars, rank_col), ".sample_row")
  frame_row <- free_name(c(match_vars, rank_col, sample_row), ".frame_row")
  sample_keys[[sample_row]] <- seq_len(nrow(sample_keys))
  frame_keys[[frame_row]] <- seq_len(nrow(frame_keys))
  matched <- inner_join(sample_keys, frame_keys, by = match_vars)
  refuse_unmatched_units(nrow(sample_keys) - nrow(matched), match_vars)
  matched <- matched[order(matched[[sample_row]]), , drop = FALSE]

  structure(matched[[frame_row]], rank = matched[[rank_col]])
}

#' Refuse sampled units that no frame row matches
#'
#' Dropping them would shrink the matrix without a word.
#' @noRd
refuse_unmatched_units <- function(n_unmatched, match_vars) {
  if (n_unmatched == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{n_unmatched} sampled unit{?s} match{?es/} no row of the frame.",
      "i" = "Units are matched on {.val {match_vars}}, the columns the
             sample still holds as execution drew them.",
      "i" = "The frame's values differ there from the sampled rows'. Pass
             the frame the sample was drawn from, or drop the differing
             columns from the sample."
    ),
    call = NULL,
    class = "samplyr_error_joint_frame_key"
  )
}

#' Assemble joint probability matrix from per-group matrices
#'
#' Initializes the full matrix with the products of the first moments, then
#' overwrites each diagonal block with the within-group joint matrix.
#' Groups are drawn independently, so units in different groups have
#' `E(n_k n_l) = E(n_k) E(n_l)`, which is `pi_k pi_l` without replacement.
#' A without-replacement block's diagonal is its first moment. A WR or PMR
#' block's diagonal is `E(n_k^2)`, so it carries its first moments in the
#' `"expected"` attribute, and the assembled matrix keeps them for the next
#' level of nesting.
#' @noRd
assemble_block_diagonal <- function(matrices) {
  matrices <- Filter(Negate(is.null), matrices)
  if (length(matrices) == 0) {
    return(NULL)
  }
  if (length(matrices) == 1) {
    return(matrices[[1]])
  }

  expected <- lapply(matrices, attr, "expected")
  carried <- !vapply(expected, is.null, logical(1))
  first_moments <- unlist(Map(
    function(mat, e) e %||% diag(mat),
    matrices,
    expected
  ))
  result <- outer(first_moments, first_moments)

  offset <- 0L
  for (mat in matrices) {
    n_block <- nrow(mat)
    idx <- seq(offset + 1L, offset + n_block)
    result[idx, idx] <- mat
    offset <- offset + n_block
  }

  ranks <- lapply(matrices, attr, "rank")
  ranked <- !vapply(ranks, is.null, logical(1))
  if (all(ranked)) {
    attr(result, "rank") <- unlist(ranks)
  } else if (any(ranked)) {
    abort_samplyr(
      "Joint blocks disagree on whether their rows carry a sample rank.",
      class = "samplyr_error_internal"
    )
  }
  if (any(carried)) {
    attr(result, "expected") <- first_moments
  }
  flags <- lapply(matrices, attr, "exact")
  if (any(!vapply(flags, is.null, logical(1)))) {
    attr(result, "exact") <- unlist(Map(
      function(mat, f) f %||% rep(FALSE, nrow(mat)),
      matrices,
      flags
    ))
  }
  result
}

#' Attach the sample rank of each row of one pool's joint block
#'
#' The rank is the row's first appearance among the stage's sampled units.
#' Blocks are built parent by parent and stratum by stratum, and
#' `order_by_joint_rank()` puts the assembled matrix back in sample order,
#' which is the order survey pairs matrix rows with sample rows in.
#' @noRd
with_joint_rank <- function(mat, rank) {
  if (is_null(mat)) {
    return(mat)
  }
  if (length(rank) != nrow(mat)) {
    abort_samplyr(
      "A joint block has {nrow(mat)} row{?s} but {length(rank)} sample rank{?s}.",
      class = "samplyr_error_internal"
    )
  }
  attr(mat, "rank") <- rank
  mat
}

#' Order a stage's joint matrix by first appearance in the sample
#' @noRd
order_by_joint_rank <- function(mat) {
  rank <- attr(mat, "rank")
  if (is_null(mat) || is_null(rank)) {
    return(mat)
  }
  ord <- order(rank)
  expected <- attr(mat, "expected")
  exact <- attr(mat, "exact")
  mat <- mat[ord, ord, drop = FALSE]
  if (!is_null(expected)) {
    attr(mat, "expected") <- expected[ord]
  }
  if (!is_null(exact)) {
    attr(mat, "exact") <- exact[ord]
  }
  mat
}

#' The export's rows that hold a unit selected at stage `k`
#'
#' A zero row stands for a selected unit at the stages above its record's
#' stage only. From that stage on it is a placeholder.
#' @noRd
stage_unit_rows <- function(rows, k) {
  zero_from <- attr(rows, "zero_from")
  if (is_null(zero_from) || all(is.na(zero_from))) {
    return(rows)
  }
  vctrs::vec_slice(rows, is.na(zero_from) | zero_from > k)
}

#' Drop the first moments a WR or PMR joint matrix carried through assembly
#'
#' The `exact` flags go too, unless the variance code keeps them.
#' @noRd
drop_joint_first_moments <- function(mat) {
  if (!is_null(mat)) {
    attr(mat, "expected") <- NULL
    if (!isTRUE(joint_flags$keep_exact)) {
      attr(mat, "exact") <- NULL
    }
  }
  mat
}

#' The composed design a within-pool second phase exports as, if any
#'
#' The export tries this composition before the fixed-phase-1 route, as
#' `composed_subsample()` does, so the matrices describe the design it
#' builds. A fixed phase 1 it does not compose keeps its own design.
#' @noRd
composed_within_pool <- function(x) {
  phase_info <- survey_phase_info(x)
  if (!phase_info$is_twophase || survey_is_activation(phase_info)) {
    return(NULL)
  }
  compose_within_pool_subsample(x)
}

#' Whether a method's joint expected hits read nsim
#'
#' Only a registered method whose joint_fn declares `nsim`. No built-in
#' matrix is simulated, and sondage refuses an nsim nothing reads.
#' @noRd
joint_reads_nsim <- function(method) {
  name <- sondage_method_name(method)
  if (!sondage::is_registered_method(name)) {
    return(FALSE)
  }
  fn <- sondage::method_spec(name)$joint_fn
  is.function(fn) && "nsim" %in% names(formals(fn))
}
