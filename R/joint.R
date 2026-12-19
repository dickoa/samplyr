#' Compute pairwise joint expectations from a sample
#'
#' `joint_expectation()` computes the second-order design quantities of the
#' PPS stages of a sample: the joint inclusion probabilities
#' \eqn{\pi_{kl}}{pi_kl} of a stage drawn without replacement, and the joint
#' expected hits \eqn{E(n_k \cdot n_l)}{E(n_k * n_l)} of a stage drawn with
#' replacement or minimum replacement. With `period`, it computes how two
#' occasions of a scheduled master overlap.
#'
#' Without `frame`, the computation uses the frame digest recorded at
#' execution, so the frame is not required, for example when it is
#' confidential. The digest must contain the complete first-order values of
#' each pool, inclusion probabilities or expected hits. It contains them for
#' cluster stages and for element stages with a constant value, and for
#' element stages with varying values only with
#' `execute(frame_digest = "full")`. When the digest contains only a
#' summarized distribution, `joint_expectation()` stops with an error and
#' does not approximate. Pass the frame instead. A complete record of
#' approximate targets does not make these targets exact.
#'
#' A sample drawn from separate stage registers requires its digest or all of
#' the registers, in the order they were passed to [execute()]. A single frame
#' is not accepted, because a lower-stage register has no rows for the
#' population selected at an upper stage.
#'
#' @inheritParams as_svydesign
#' @param frame The frame passed to [execute()]: one data frame, or a list of
#'   the stage registers, one per executed stage, in the order passed to
#'   [execute()]. Each frame must contain the columns used by its stage
#'   (strata variables, cluster variables, measure of size), and its units
#'   must be identifiable within each stratum and cluster by their column
#'   values. `NULL`, the default, uses the frame digest recorded on the
#'   sample.
#'
#'   The frame is checked against the digest. Other columns, another row
#'   order or other column types are accepted when every pool keeps the size
#'   and the first-order values of the draw. Added or removed rows, a changed
#'   design value or a missing design column stop with an error.
#'
#'   For a stage whose method depends on row order (`systematic`,
#'   `pps_systematic`, `pps_systematic_mr`, `pps_chromy`, registered methods),
#'   any difference stops with an error, because the matrix depends on the
#'   order. The first-order value of each sampled unit must also be that of
#'   the draw, with its certainty and the integer part of its expected hits
#'   exactly equal. Another version of samplyr or sondage can change these
#'   values on the same frame.
#'
#'   A sample executed with `frame_digest = "none"` has no digest to check
#'   the frame against, and `joint_expectation()` warns.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages Stage numbers to compute, or `NULL` (the default) for every
#'   PPS stage. The other stages have a `NULL` element in the list.
#' @param period,subround Two occasions of a scheduled master, which select
#'   the activation mode. The result then describes how the two occasions of
#'   the rotation overlap, not how the master was selected. They are matched
#'   as pairs, as in [execute()], and must name exactly two occasions, such as
#'   `period = c(2, 3)` on a schedule without subrounds, or
#'   `period = c(1, 2), subround = c(2, 1)` for month 2 of quarter 1 and
#'   month 1 of quarter 2. The same occasion twice gives the joint expectation
#'   within one occasion. `NULL`, the default, computes the stage matrices.
#'   `period` and `subround` cannot be combined with `stages`, `frame`, `nsim`
#'   or `seed`, which the activation mode does not use.
#' @param nsim Number of simulations (default 10000), passed to the
#'   `joint_fn` of a registered method drawn with replacement when that
#'   function has an `nsim` argument. Built-in methods ignore `nsim`. The
#'   section on exact and approximate computation gives the accuracy of each
#'   method.
#' @param seed Seed of the simulation of a registered method (default 1),
#'   ignored by the built-in methods. The random stream of the session is
#'   restored afterwards, so the result depends only on the sample, `nsim`
#'   and `seed`, and a later [execute()] is not affected.
#'
#' @return With `period`, a tibble with one row per block of the frozen
#'   assignment, described in the section on the activation mode. Otherwise,
#'   a named list with one element per executed stage.
#'   - For a PPS stage drawn without replacement, the element is a square
#'     matrix of joint inclusion probabilities \eqn{\pi_{kl}}{pi_kl}, for
#'     use with [survey::ppsmat()].
#'   - For a PPS stage drawn with replacement or minimum replacement
#'     (`pps_multinomial`, `pps_chromy`, `pps_systematic_mr`), the element is
#'     a square matrix of joint expected hits
#'     \eqn{E(n_k \cdot n_l)}{E(n_k * n_l)}.
#'   - For a stage without unequal probabilities (SRS, systematic), or a
#'     stage not in `stages`, the element is `NULL`.
#'
#'   Rows and columns are the sampled units of the stage in the order of
#'   their first appearance in the rows exported by [as_svydesign()]. These
#'   are the rows of the sample, followed by a zero row for each selected
#'   primary unit with no unit selected at the later stages. For a sample with
#'   one row per stage-1 unit, the stage-1 matrix therefore follows the
#'   exported rows, as [survey::ppsmat()] requires. At a stage drawn with
#'   replacement, the repeated hits of a unit appear once, so the dimension is
#'   the number of distinct sampled units or clusters. At a later stage below
#'   a parent drawn with replacement, each hit of the parent defines a
#'   separate conditional block, so the same unit can appear in more than one
#'   block.
#'
#'   Each matrix is dense and covers every sampled unit of the stage, across
#'   pools as well as within them, so `m` sampled units take
#'   \eqn{8 m^2}{8 m^2} bytes, for example 0.8 GB for 10,000 units. For a
#'   large stage, request only the stages needed with `stages`.
#'
#' @details
#' For each PPS stage, `joint_expectation()` recomputes the first-order
#' quantities of the whole population from the method and the measure of
#' size, with the stratum sample sizes of the allocation used by [execute()]
#' (proportional, Neyman, optimal and others), so they are those of the draw.
#' The joint function of sondage for the method then gives the submatrix of
#' the sampled units.
#'
#' In a stratified stage, or a stage drawn within clusters, the joint
#' quantities are computed within each group, and the entry of two units of
#' different groups is the product of their marginal values. The rows are
#' then ordered by the first appearance of each unit in the sample, so the
#' units of one group need not be contiguous. Below a parent drawn with
#' replacement, match the matrix to the stage identities in this order, not
#' to every row of the sample, because the rows below a unit selected more
#' than once are repeated.
#'
#' With certainty selections (\eqn{\pi_i = 1}{pi_i = 1}) at a stage drawn
#' without replacement, the joint probabilities of the other units are
#' computed from their reduced \eqn{\pi}{pi} vector, and the full matrix has
#' \eqn{\pi_{ij} = 1}{pi_ij = 1} for two certainty units and
#' \eqn{\pi_{ij} = \pi_j}{pi_ij = pi_j} for a certainty unit \eqn{i}{i} and
#' another unit \eqn{j}{j}.
#'
#' With a certainty rule at a stage drawn with replacement or minimum
#' replacement, each certainty unit is selected once, and its number of hits
#' is 1 in every sample:
#' \eqn{E(K_i K_j) = 1}{E(K_i * K_j) = 1} for two certainty units, the
#' diagonal included, and \eqn{E(K_i K_j) = E(K_j)}{E(K_i * K_j) = E(K_j)}
#' when only \eqn{i}{i} is a certainty unit. The other units are drawn with
#' the remaining hits, in proportion to their sizes.
#'
#' A second phase drawn with equal probabilities within each final-stage pool
#' of phase 1 is exported by [as_svydesign()] as the design of phase 1 with a
#' smaller final sample size. Its matrices are those of that design. Each
#' stage above the last is a stage of phase 1, computed from the digest of
#' phase 1 or from `frame`, which is then the frame of phase 1, in the order
#' of the exported rows, and `stages` numbers the stages of that design. The
#' last stage is drawn with equal probabilities and has no matrix.
#'
#' # Exact vs. approximate computation
#'
#' The accuracy of the matrix depends on the selection method, as the two
#' tables below show. [variance_estimation] describes how a matrix enters a
#' variance estimate. For a fixed-size PPS stage drawn without replacement,
#' the default linearized export does not use these matrices and uses
#' Brewer's approximation instead (Berger 2004).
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
#' \eqn{\pi_{kl} = \pi_k \pi_l}{pi_kl = pi_k * pi_l} for
#' \eqn{k \neq l}{k != l}, and the diagonal contains the first-order
#' probabilities \eqn{\pi_k}{pi_k}. Unconstrained cube also uses the
#' high-entropy approximation.
#'
#' Under systematic PPS, some pairs often have a joint probability of zero.
#' The exact matrix describes the design, but a zero joint probability rules
#' out a design-unbiased variance estimator, and joint probabilities near
#' zero make it unstable.
#'
#' \eqn{^*}With two draws left in a selection pool after its certainty units,
#' the joint probabilities of Brewer's method have a closed form, those of
#' Sampford's method (Brewer 1975). With more draws, their computation grows
#' combinatorially with the sample size (Brewer 1975, sec. 3), so sondage
#' computes them exactly on a pool small enough to enumerate, as
#' `sondage::method_spec()` states. A larger pool uses the high-entropy
#' approximation, whose cost is \eqn{O(N^2)}{O(N^2)}. The approximation
#' assumes a design close to the maximum-entropy design with the same
#' \eqn{\pi_i}{pi_i} (\enc{Hájek}{Hajek} 1964; Brewer and Donadio 2003).
#' Strong ordering, balancing or extreme probabilities can break that
#' assumption, so check the variance and the interval coverage for the
#' intended design and population. SPS and Pareto also use the
#' approximation, with approximate first-order targets.
#'
#' Under a fixed sample size, the joint probabilities of a unit with the
#' others sum to \eqn{(n - 1) \pi_k}{(n - 1) pi_k}. When the approximate
#' matrix of a selection pool departs from that sum beyond the tolerance of
#' sondage, `joint_expectation()` reports the stage in one warning. The check
#' uses row sums, so a matrix that passes it can still be far from the exact
#' values for some pairs. The approximation can give two units with large
#' probabilities a joint probability above \eqn{\pi_k \pi_l}{pi_k pi_l}, so a
#' Sen-Yates-Grundy variance computed from it can be negative.
#'
#' Bounded cube, LPM2 and SCPS designs stop with an error, because count
#' constraints and spatial spreading change the joint selection beyond the
#' approximation. [variance_estimation] gives their replicate variance.
#'
#' A method registered with `sondage::register_method()` has the joint
#' probabilities returned by its `joint_fn`, with the accuracy of that
#' function. A method registered without `joint_fn`, or a registered method
#' drawn with `spread`, stops with an error.
#'
#' At a stage drawn on the zones of a certainty plan, each zone is a separate
#' draw, so PSUs of different zones have the product of their inclusion
#' probabilities. Only `pps_systematic` requires `frame` there, because its
#' joint probabilities depend on the order of the PSUs. A plan with one PSU
#' per zone stops with an error: two PSUs of one zone are never selected
#' together, so no unbiased variance estimator can use its matrix.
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
#' | `cube_wr`           | Unavailable, no known joint expected hits     |
#' | registered          | From the method's `joint_fn`                  |
#'
#' For `pps_multinomial`, \eqn{E(n_k \cdot n_l) = n(n-1) p_k p_l + n p_k
#' \mathbf{1}_{k=l}}{E(n_k * n_l) = n(n-1) p_k p_l + n p_k 1(k=l)}. For
#' `pps_chromy`, sondage assigns the integer part of the expected hits of each
#' unit deterministically and applies Chromy's procedure to the fractional parts
#' from a random start in the circular list. Chauvet (2021) gives the joint
#' probabilities of this randomized procedure in closed form, so the matrix
#' is exact.
#'
#' `pps_systematic_mr` uses one random start, so its matrix follows from the
#' overlap of the intervals of the units on the cumulated sizes, in the order
#' of the pool. Two units whose intervals are never covered by one random
#' start have \eqn{E(n_k n_l) = 0}{E(n_k * n_l) = 0}. Such a pair is never in
#' one sample, so the matrix of the sampled units does not show the zero. The
#' zero still rules out a design-unbiased variance estimator from one sample,
#' so the export treats the stage as drawn with replacement
#' ([variance_estimation]).
#'
#' # Activation mode
#'
#' A scheduled master assigns every unit to a panel at the draw and freezes
#' the quotas of each block by panel, so the overlap of two occasions of the
#' rotation is already determined. `joint_expectation(master, period = ,
#' subround = )` computes it from the record for two occasions, `t` first
#' and `u` second, without the frame or a simulation.
#'
#' Conditional on the frozen quotas, the panels inside a block of `m`
#' assignment units are a random arrangement of the labels of that block. Let
#' \eqn{a_t}{a_t} and \eqn{a_u}{a_u} be the numbers of units of the block in
#' the panels active at each occasion, and \eqn{a_{tu}}{a_tu} the number in
#' panels active at both. Then
#'
#' \deqn{P(i \in W_t) = a_t / m}{P(i in W_t) = a_t / m} \deqn{P(i \in W_t, i \in
#' W_u) = a_{tu} / m}{P(i in W_t and W_u) = a_tu / m} \deqn{P(i \in W_t, j \in
#' W_u) = \frac{a_t a_u - a_{tu}}{m (m - 1)}}{P(i in W_t, j in W_u) = (a_t a_u -
#' a_tu) / (m (m - 1))}
#'
#' for units \eqn{i \neq j}{i != j} of one block, and the product of the
#' marginals for units of different blocks, whose arrangements are drawn
#' independently. The joint expectation within one occasion is the third
#' expression with `t == u`.
#'
#' The result has one row per block and stays small at any sample size.
#' Every entry of the full matrix can be recovered from it, because within a
#' block the joint expectations take two values only. The conditional
#' covariance matrix is block-diagonal, but the matrix of joint probabilities
#' is not, because across blocks the joint probability is
#' \eqn{p_i p_j}{p_i p_j}, which is generally not zero, whereas the
#' covariance is zero.
#'
#' `pool`, `stratum`, `class` and `block` identify the block, and
#' `period_t`, `subround_t`, `period_u` and `subround_u` the two occasions, in
#' the order given. `units` is \eqn{m}{m}. `take_t` and `take_u` are
#' \eqn{a_t}{a_t} and \eqn{a_u}{a_u}, and `shared` is \eqn{a_{tu}}{a_tu}.
#' `prob_t` and `prob_u` are the marginals. `joint_same` and `joint_distinct`
#' are the two joint expectations, the conditional counterparts of the
#' longitudinal and the joint longitudinal inclusion probabilities of
#' \enc{Tillé}{Tille} (2020, sec. 8.2.2). `has_pair` is `FALSE` for a block of
#' one unit, which has no pair of distinct units, and `joint_distinct` is
#' then `NA`, not zero.
#'
#' Quotas are often unequal, because a pool that is not a multiple of the
#' block size gives one block an extra unit, so they are read from the record
#' and not derived from the number of panels. A certainty block is permanent
#' and active at every occasion, so its `joint_distinct` is exactly one.
#'
#' These are joint expectations of the activation indicators, conditional on
#' the phase-1 units and the frozen quotas. They are not the unconditional
#' joint inclusion probabilities of the two-phase design, which also include
#' the pairwise term of the master, and `joint_expectation()` does not
#' combine the two for the variance of a change. [as_svydesign()] exports an
#' occasion for ordinary totals.
#'
#' The activation mode requires the master, with the occasions in `period` and
#' `subround`, so no occasion is executed first.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' ## A single-stage stratified Sampford sample, whose joint matrix is exact
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 5, method = "pps_sampford", mos = households) |>
#'   execute(bfa_eas, seed = 2025)
#'
#' jip <- joint_expectation(sample, bfa_eas)
#'
#' # The matrix has one row per sampled unit, in the order of the exported
#' # rows, and "YG" gives the Sen-Yates-Grundy form of the variance
#' svy <- as_svydesign(
#'   sample,
#'   pps = survey::ppsmat(jip[[1]], tolerance = 0),
#'   variance = "YG"
#' )
#' survey::svytotal(~population, svy)
#'
#' ## A sample drawn from one register per stage
#' # Pass the registers as a list. The CPS stage also has an exact joint
#' # matrix.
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
#' ## Activation mode: the overlap of two occasions of a rotation
#' # Four panels rotate two at a time, so each is active at two consecutive
#' # occasions.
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
#' Brewer's approximation of the default export:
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
  # A phase 2 within phase 1's final pools is exported as phase 1's design, so
  # its matrices come from phase 1's frame or digest, in export row order.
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
    digest <- read_frame_digest(drawn_from)
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "No {.arg frame} was given, and the sample has no frame digest.",
          "i" = "Pass the frame used by {.fn execute}, or execute the design again with {.code frame_digest = \"full\"}."
        ),
        class = "samplyr_error_no_digest"
      )
    }
    if (identical(digest$status, "invalidated")) {
      abort_samplyr(
        c(
          "The frame digest of this sample is invalidated, so a computation
           from the digest would describe the sample before it was modified.",
          "i" = "Pass the frame used by {.fn execute} instead."
        ),
        class = "samplyr_error_digest_invalidated"
      )
    }
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)

  frames <- NULL
  if (!is_null(frame)) {
    frames <- normalize_joint_frames(x, frame, stages_executed)
  }

  stages_requested <- if (is_null(stages)) {
    stages_executed
  } else {
    normalize_stage_selector(stages, stages_executed, what = "executed stages")
  }

  # Reject a frame other than the executed one before any matrix.
  if (!is_null(frames)) {
    check_joint_frame(x, frames, design, stages_executed, stages_requested)
  }
  # The rows passed to survey at export, with the zero row of each primary unit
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

      constrained <- joint_constraints_problem(draw_spec, stage_idx)
      if (!is_null(constrained)) {
        abort_problem(constrained)
      }

      check_registered_joint(draw_spec)

      zoned <- joint_zone_problem(draw_spec, stage_idx)
      if (!is_null(zoned)) {
        abort_problem(zoned)
      }
      from_register <- is_null(frame) && draws_by_zone(draw_spec)
      if (from_register && joint_order_dependent(draw_spec)) {
        abort_zoned_joint(
          "Those of {.val {method}} depend on the order of the PSUs in each
           zone, which the sample does not record."
        )
      }

      balanced_wr <- joint_balanced_wr_problem(draw_spec, stage_idx)
      if (!is_null(balanced_wr)) {
        abort_problem(balanced_wr)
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
          if (from_register) {
            compute_stage_jip_register(stage_rows, draw_spec, stage_idx)
          } else if (is_null(frame)) {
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
  warn_samplyr(
    c(
      "The approximate joint inclusion probabilities of stage {stage}, drawn
       with {.val {method}}, depart from the fixed-size identity in
       {length(defects)} of its selection pools.",
      "x" = "Under a fixed sample size, the joint probabilities of a unit with
             the others sum to (n - 1) times its inclusion probability, and the
             high-entropy approximation does not meet that identity there.
             {worst}",
      "i" = "The approximation is less accurate for large inclusion
             probabilities. {.val pps_cps} and {.val pps_sampford} have exact
             joint probabilities."
    ),
    class = "samplyr_warning_joint_approximation",
    call = call
  )
}

#' Stop with an error for a registered method that cannot supply its joint
#' probabilities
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
        "The method {.val {method}} is not registered in this session.",
        "i" = "Register it with {.fn sondage::register_method} to compute its joint probabilities."
      ),
      class = "samplyr_error_unknown_method",
      call = call
    )
  }
  unregistered <- joint_registered_problem(draw_spec)
  if (!is_null(unregistered)) {
    abort_problem(unregistered, call = call)
  }
  invisible(NULL)
}

#' No joint probabilities under count bounds or spatial spreading
#' @noRd
joint_constraints_problem <- function(draw_spec, stage = 1L) {
  if (is_null(draw_spec$bounds) && is_null(draw_spec$spread)) {
    return(NULL)
  }
  method <- draw_spec$method
  problem(
    "samplyr_error_joint_method_unsupported",
    c(
      "Joint inclusion probabilities are not available for the method {.val
       {method}} with its declared constraints.",
      "i" = "Count bounds and spatial spreading change the joint selection
             beyond the available approximation."
    ),
    paste0(
      "No joint inclusion probabilities for ",
      method,
      " with its declared constraints"
    ),
    stage = stage
  )
}

#' No joint probabilities for a method registered without `joint_fn`
#' @noRd
joint_registered_problem <- function(draw_spec, stage = 1L) {
  if (is_null(draw_spec$method_type)) {
    return(NULL)
  }
  method <- draw_spec$method
  spec <- custom_method_spec(method)
  if (!is_null(spec$joint_fn)) {
    return(NULL)
  }
  quantity <- if (identical(spec$type, "wr")) {
    "Joint expected hits are"
  } else {
    "Joint inclusion probabilities are"
  }
  problem(
    "samplyr_error_joint_method_unsupported",
    c(
      "{quantity} not available for the method {.val {method}}.",
      "i" = "The method was registered without {.arg joint_fn}. Register it
             again with a {.arg joint_fn}."
    ),
    paste0(
      method,
      " was registered without joint_fn, so it has no",
      " joint inclusion probabilities"
    ),
    stage = stage
  )
}

#' No joint probabilities for a stage that draws one PSU per zone
#' @noRd
joint_zone_problem <- function(draw_spec, stage = 1L) {
  if (!draws_one_per_zone(draw_spec)) {
    return(NULL)
  }
  problem(
    "samplyr_error_joint_method_unsupported",
    c(
      "Joint inclusion probabilities are not computed for a stage with one PSU
       per zone.",
      "i" = "Two PSUs of one zone are never selected together, so no unbiased
             variance estimator can use the matrix. The Sen-Yates-Grundy form
             is zero for the other pairs.",
      "i" = "The default {.fn as_svydesign} export collapses the zones into the
             variance strata of the plan instead."
    ),
    "Joint inclusion probabilities are not computed for a stage with one PSU
     per zone",
    stage = stage
  )
}

#' No joint expected hits for a balanced draw with replacement
#' @noRd
joint_balanced_wr_problem <- function(draw_spec, stage = 1L) {
  method <- draw_spec$method
  if (!method %in% balanced_wr_methods) {
    return(NULL)
  }
  problem(
    "samplyr_error_joint_method_unsupported",
    c(
      "Joint expected hits are not available for the selection method {.val
       {method}}.",
      "i" = "The balanced draw with replacement has no known joint expected
             hits."
    ),
    paste0("No joint expected hits for ", method),
    stage = stage
  )
}

#' Stop with an error for a frame that is not the frame of the draw
#'
#' The frame path recomputes every pool from the frame it receives, so a
#' with a different frame the joint probabilities are those of a selection
#' that did not happen. The digest recorded at execution is the reference.
#'
#' Its fingerprint is computed over the columns of the design in row order,
#' so it also changes when rows are reordered or a column changes type, as
#' after a round trip through a file or a database. When it differs, the
#' frame is accepted if every pool keeps its size and its inclusion
#' probabilities or expected hits, on which the matrix of an order-free
#' method depends. An order-dependent method is rejected on any difference,
#' because its matrix is that of the order, which neither record can
#' confirm. Without a digest there is nothing to compare against, and a
#' warning is raised instead of an error.
#' @noRd
check_joint_frame <- function(
  x,
  frames,
  design,
  stages_executed,
  stages_requested,
  call = caller_env()
) {
  digest <- read_frame_digest(x)
  if (is_null(digest)) {
    warn_samplyr(
      c(
        "The frame could not be checked against the one the sample was
         drawn from.",
        "i" = "The sample has no frame digest ({.code frame_digest =
               \"none\"}). The joint probabilities are computed on the frame as
               given."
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
          "i" = "Pass the frame used by {.fn execute}, in its original row
                 order, or omit {.arg frame} to use the digest. To preview
                 inclusion probabilities on another frame, use {.fn
                 exante_expectation} or {.fn frame_summary}."
        ),
        class = "samplyr_error_joint_frame_mismatch",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Resolve the frame each executed stage was drawn from
#'
#' A data frame is the shared frame that every stage used. A list is the
#' ordered registers, matched to stages as `execute()` matched them. The
#' frame mode recorded by the sample makes a wrong shape detectable: a
#' single lower register given for a multi-register sample contains no rows
#' for the population of an upper stage, and would otherwise produce a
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
          "This sample was drawn from {record$n_supplied} separate registers,
           so one frame does not cover it.",
          "x" = "The register of one stage has no rows for the population
                 selected at an earlier stage.",
          "i" = "Pass the list of the registers in the order given to {.fn
                 execute}, or omit {.arg frame} to use the recorded frame
                 digest."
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
        "The sample has {n_stages} executed stage{?s}, but {length(frame)}
         frame{?s} {?was/were} given.",
        "i" = "Pass one frame that covers every stage, or the frames given to
               {.fn execute}, in the same order."
      ),
      class = "samplyr_error_frame_count",
      call = call
    )
  }
  frame
}

#' Compute the sampled joint matrix of one stage from the frame digest
#'
#' The digest records, per selection pool, the exact resolved vector of
#' inclusion probabilities or expected hits and the selected positions,
#' which is all the joint computation requires: no frame access, no
#' allocation replay. Pools are
#' independent selections, so cross-pool entries of the stage matrix are
#' products of the marginals. The covariance is block-diagonal over pools.
#' The joint matrix itself is not.
#'
#' Row order matches first appearance in the sample. The sample rows
#' show where each selection appears (the verified
#' sample_row locator for element stages, the selected ancestry keys
#' matched against the sample columns for cluster stages). Blocks are
#' assembled pool by pool, then rows are ordered by that sample rank.
#'
#' Summarized representations of the first-order values are rejected and
#' not converted into apparently exact joint probabilities.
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
  # A sample's digest has every stage executed for the sample.
  if (is.na(pos)) {
    abort_internal(
      "Internal error: the frame digest does not cover stage {stage_idx}."
    )
  }
  st <- digest$stages[[pos]]
  draw_spec <- design$stages[[stage_idx]]$draw_spec

  if (!st$storage %in% c("units", "constant")) {
    hits <- identical(st$chance_kind, "expected_hits")
    values <- if (hits) "expected hits" else "inclusion probabilities"
    value <- if (hits) "expected hits" else "inclusion probability"
    abort_samplyr(
      c(
        "The {values} of stage {stage_idx} were recorded as a summarized
         distribution, which does not give exact joint expectations.",
        "i" = "Execute the design again with {.code frame_digest = \"full\"} to
               record the {value} of every unit, or pass the {.arg frame} used
               by {.fn execute}."
      ),
      class = "samplyr_error_digest_summarized",
      chance_kind = st$chance_kind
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
        draw_columns(wr_ancestor_ids),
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
      # The sorted groups that contain each key, so the groups that contain
      # every key of a pool are their intersection.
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
        "Stage {stage_idx} has pools whose inclusion probabilities are recorded
         as unavailable.",
        "i" = "Pass the {.arg frame} used by {.fn execute} to compute this
               stage."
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

#' Compute the joint matrix of a zoned stage from the plan's register
#'
#' The digest does not identify the PSUs that were not selected, so it cannot
#' place them in their zones. The register of the certainty plan has every PSU
#' with its size and zone, and its sizes are those of the frame, which
#' `execute()` verified. It does not have the order of the frame, so the
#' method must not depend on it. The probabilities are compared with those
#' recorded for the selected PSUs.
#' @param rows The stage's unit rows, in sample order.
#' @noRd
compute_stage_jip_register <- function(
  rows,
  draw_spec,
  stage_idx,
  call = caller_env()
) {
  plan <- draw_spec$certainty_plan
  register <- plan$register
  at <- register_id_positions(
    rows[[plan$id_var]],
    register$psu_id,
    plan$id_var,
    call = call
  )
  rank <- which(!duplicated(at))
  if (length(rank) == 0L) {
    return(NULL)
  }
  zone <- paste(match(register$stratum, register$stratum), register$zone)
  zone[is.na(register$zone)] <- NA_character_
  zoned <- !is.na(zone)
  pik <- as.numeric(register$certainty)
  pik[zoned] <- certainty_remainder_chance(
    register$N[zoned],
    n_draw = NULL,
    zone = zone[zoned],
    m = plan$n_psu_per_zone
  )
  if (
    anyNA(at) ||
      any(chances_differ(pik[at[rank]], rank, rows, stage_idx, draw_spec))
  ) {
    abort_zoned_joint(
      "The register of the plan does not give the inclusion probabilities
       recorded for the selected PSUs.",
      call = call
    )
  }
  # The units are in the order of their first rows, which is the sample's.
  assemble_jip_zoned(pik, zone, draw_spec$method, at[rank])
}

#' Stop with an error for a zoned stage whose matrix requires the frame
#' @param reason A cli string, read in the caller's environment.
#' @noRd
abort_zoned_joint <- function(
  reason,
  call = caller_env(),
  .envir = parent.frame()
) {
  abort_samplyr(
    c(
      "The joint probabilities of a stage drawn on the zones of a certainty
       plan cannot be computed without {.arg frame}.",
      "x" = reason,
      "i" = "Pass the {.arg frame} used by {.fn execute}."
    ),
    class = "samplyr_error_digest_unavailable",
    call = call,
    envir = .envir
  )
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
    draw_columns(wr_ancestor_ids),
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
        abort_internal(
          "Could not match a sampled parent occurrence to the frame."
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

#' The columns of the stage weight and the certainty flag of each unit
#' @noRd
recorded_chance_cols <- function(stage_idx) {
  paste0(c(".weight_", ".certainty_"), stage_idx)
}

#' Stop with an error for a frame whose probabilities differ from the draw
#'
#' The frame matches the recorded one, but the inclusion probabilities or
#' expected hits computed from it can still differ from those of the draw
#' when another version of samplyr or sondage drew the sample, as when a
#' value within rounding of one became one. A tolerance cannot detect such a
#' change, so the certainty of each sampled unit, and for expected hits its
#' integer part, must agree, as must its value within a relative 1e-9.
#' `joint` contains one row per sampled unit with its `rank`, the first row
#' of the unit in `sample_df`.
#' @noRd
check_frame_chances <- function(
  joint,
  sample_df,
  stage_idx,
  draw_spec,
  call = caller_env()
) {
  rank <- attr(joint, "rank")
  if (is_null(joint) || is_null(rank)) {
    return(invisible(NULL))
  }
  differs <- chances_differ(
    attr(joint, "expected") %||% diag(joint),
    rank,
    sample_df,
    stage_idx,
    draw_spec
  )
  if (!any(differs)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "On this frame, the inclusion probabilities of stage {stage_idx} differ
       from those of the draw.",
      "x" = "{sum(differs)} sampled unit{?s} would have another inclusion
             probability, certainty or integer part of expected hits, as when
             the sample was drawn by another version of samplyr or sondage.",
      "i" = "Omit {.arg frame} to use the inclusion probabilities recorded in
             the frame digest, or execute the design again with this version."
    ),
    class = "samplyr_error_joint_frame_mismatch",
    call = call
  )
}

#' Which units have another chance than the recorded one
#'
#' The comparison of `check_frame_chances()`.
#' @param computed The inclusion probability or expected hits of each unit.
#' @param rank The first row of each unit in `sample_df`.
#' @return One logical value per unit, or `FALSE` when the sample has no
#'   record to compare with.
#' @noRd
chances_differ <- function(computed, rank, sample_df, stage_idx, draw_spec) {
  cols <- recorded_chance_cols(stage_idx)
  if (!cols[1] %in% names(sample_df)) {
    return(FALSE)
  }
  recorded <- 1 / sample_df[[cols[1]]][rank]
  hits <- is_multi_hit_method(draw_spec)
  differs <- abs(computed - recorded) > 1e-9 * abs(recorded)
  if (hits) {
    differs <- differs |
      whole_hit_parts(computed)$whole != whole_hit_parts(recorded)$whole
  } else if (cols[2] %in% names(sample_df)) {
    certain <- sample_df[[cols[2]]][rank] %in% TRUE
    differs <- differs | is_certainty_probability(computed) != certain
  }
  differs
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
    abort_internal(
      "Could not match a sampled stratum to the frame."
    )
  }

  block_matrices <- lapply(seq_along(sample_groups$indices), function(i) {
    stratum_id <- sample_groups$keys[[i]]
    frame_rows <- frame_groups$indices[[frame_group_pos[[i]]]]
    group_frame <- effective_frame[frame_rows, , drop = FALSE]
    group_sample <- sample_df[sample_groups$indices[[i]], , drop = FALSE]

    n_h <- n_h_lookup[[stratum_id]]
    if (is_null(n_h) || is.na(n_h)) {
      abort_internal(
        "Could not resolve target stratum sample size while computing joint probabilities."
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

  abort_internal(
    "Cannot determine target sample size for unstratified stage."
  )
}

#' Prepare the effective frame for a given stage
#'
#' Stage 1: the frame as supplied.
#' Stage k: the frame of that stage restricted to the units its parent
#' selected, through the same transition that `execute()` used. A read-only
#' reconstruction: the linkage is recomputed from the realized sample, and
#' nothing is drawn. Going through `link_stage_frame()` makes a normalized
#' register work here, since it also adds the upper-stage strata that the
#' register omits.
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

  # A take-all pool contains every pair, regardless of its sizes.
  if (pool_takes_all(draw_spec)) {
    return(compute_jip_from_pik(
      rep(1, N),
      method,
      sampled_idx,
      draw_spec = draw_spec,
      nsim = nsim
    ))
  }
  if (!is_null(mos_var)) {
    mos_vals <- frame[[mos_var]]
    if (sum(mos_vals) <= 0) {
      abort_samplyr(
        c(
          "Joint expectations by size require a pool with at least one unit
           of positive measure of size.",
          "x" = "The measure of size {.var {mos_var}} sums to zero in a pool."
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
    # Both errors are raised before a sample can exist.
    error = function(e) {
      abort_internal(
        c(
          "Internal error: the inclusion probabilities or expected hits of the stage could not be resolved.",
          "x" = conditionMessage(e)
        )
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
      abort_internal(
        "Internal error: {.arg n} must be provided for WR/PMR methods."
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
#' A Brewer matrix has `exact`, one flag per row, for the variance code.
#' @noRd
compute_jip_by_method <- function(pik, method, sampled_idx) {
  jip <- unname(sondage::joint_inclusion_prob(
    pik,
    method = sondage_method_name(method),
    sample = as.integer(sampled_idx)
  ))
  # The solver matches `pik` within a tolerance only.
  if (identical(method, "pps_cps")) {
    diag(jip) <- pik[sampled_idx]
  }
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
#' `local_joint_exact_flags()`. A user's matrix never has the flags.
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
#' integer and fractional hits, so the matrix must use the vector of the
#' draw.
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
  # The diagonal contains E(K_i^2), so other pools require E(K_i).
  attr(jeh, "expected") <- hits[sampled_distinct]
  jeh
}

#' Assemble joint expected hits separating certainty from drawn units
#'
#' A certainty unit is selected once, so its hit count is 1 regardless of
#' the draw:
#'   E(K_i K_j) = 1        if both i and j are certainty
#'   E(K_i K_j) = E(K_j)   if only i is certainty
#' The other units are drawn with `n_rest` hits over their sizes, which
#' give the remaining block. `pik` contains 1 for certainty units and the
#' expected hits of the remaining units, in pool order.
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
#' Each zone is a separate draw, independent of the others. Two units of
#' one zone have the joint probability of the method computed on that zone
#' alone, units of different zones the product of their inclusion
#' probabilities, and a certainty unit the inclusion probability of the
#' other unit. `zone` is NA for certainty units.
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
  # A certainty unit's pairs are exact, and so is a lone draw.
  exact <- rep(TRUE, length(sampled_idx))
  for (z in unique(sampled_zone[!is.na(sampled_zone)])) {
    pos <- which(sampled_zone %in% z)
    if (length(pos) < 2L) {
      next
    }
    units <- which(zone %in% z)
    block <- compute_jip_by_method(
      pik = pik[units],
      method = method,
      sampled_idx = match(sampled_idx[pos], units)
    )
    result[pos, pos] <- block
    exact[pos] <- attr(block, "exact") %||% FALSE
  }
  if (identical(method, "pps_brewer")) {
    attr(result, "exact") <- exact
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
          "i" = "The frame must have a column, or a combination of columns,
                 that identifies each unit uniquely."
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
        "i" = "The frame must have a column, or a combination of columns, that
               identifies each unit uniquely."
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

  # Row counters under names that no key column has.
  sample_row <- free_name(c(match_vars, rank_col), ".sample_row")
  frame_row <- free_name(c(match_vars, rank_col, sample_row), ".frame_row")
  sample_keys[[sample_row]] <- seq_len(nrow(sample_keys))
  frame_keys[[frame_row]] <- seq_len(nrow(frame_keys))
  matched <- inner_join(sample_keys, frame_keys, by = match_vars)
  refuse_unmatched_units(nrow(sample_keys) - nrow(matched), match_vars)
  matched <- matched[order(matched[[sample_row]]), , drop = FALSE]

  structure(matched[[frame_row]], rank = matched[[rank_col]])
}

#' Stop with an error for sampled units that no frame row matches
#'
#' Dropping them would shrink the matrix with no message.
#' @noRd
refuse_unmatched_units <- function(n_unmatched, match_vars) {
  if (n_unmatched == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{n_unmatched} sampled unit{?s} {?has/have} no matching row in the frame.",
      "i" = "Units are matched on {.val {match_vars}}, the columns of the
             sample with the values of the draw.",
      "i" = "The values of the frame differ from those of the sampled rows.
             Pass the frame the sample was drawn from, or remove the differing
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
#' block's diagonal is `E(n_k^2)`, so it stores its first moments in the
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
    abort_internal(
      "Joint blocks disagree on whether their rows have a sample rank.",
      call = current_env()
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
    abort_internal(
      "A joint block has {nrow(mat)} row{?s} but {length(rank)} sample rank{?s}.",
      call = current_env()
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

#' The rows of the export that contain a unit selected at stage `k`
#'
#' A zero row represents a selected unit only at the stages above the stage
#' of its record. From that stage on it is a placeholder.
#' @noRd
stage_unit_rows <- function(rows, k) {
  zero_from <- attr(rows, "zero_from")
  if (is_null(zero_from) || all(is.na(zero_from))) {
    return(rows)
  }
  vctrs::vec_slice(rows, is.na(zero_from) | zero_from > k)
}

#' Drop the first moments that a WR or PMR joint matrix kept through
#' assembly
#'
#' The `exact` flags are dropped too, unless the variance code keeps them.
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

#' The composed design used to export a within-pool second phase, if any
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
#' matrix is simulated, and sondage rejects an nsim that nothing reads.
#' @noRd
joint_reads_nsim <- function(method) {
  name <- sondage_method_name(method)
  if (!sondage::is_registered_method(name)) {
    return(FALSE)
  }
  fn <- sondage::method_spec(name)$joint_fn
  is.function(fn) && "nsim" %in% names(formals(fn))
}
