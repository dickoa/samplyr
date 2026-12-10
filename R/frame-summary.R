#' Summarize the population structure recorded with a sample
#'
#' An executed sample can carry a frame digest, a compact record of the
#' frames, selection pools, resolved selection chances, and allocation
#' that each stage encountered at execution time. `frame_summary()`
#' turns that record into tibbles, so the structure of the selection
#' stays readable after the original frame has gone away.
#'
#' @param x A `tbl_sample` produced by [execute()] that carries a
#'   frame digest, or a `sampling_design` restored by [read_design()]
#'   from a file written from an executed sample. That file's execution
#'   receipt carries the digest, so it supports next-round planning
#'   without the frame or the sample. With `frame`, any complete
#'   `sampling_design` will do.
#' @param frame Optional frame on which to preview what the design
#'   *would* do, in a form [execute()] accepts: one data frame for a
#'   shared hierarchy, or an ordered list of stage registers. No
#'   sampling is performed, no random numbers are drawn, and
#'   `.Random.seed` is left as it was. See "Previewing a design" below.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages An integer vector of stage numbers to report, or
#'   `NULL` (default) for all recorded stages. With `frame`, only the
#'   stages up to the last one named are resolved, so the frame needs the
#'   variables of those stages only, as [execute()] does with `stages`.
#' @param scope Denominator basis for population sizes and take rates.
#'   `"eligible"` (default) counts the units eligible for the recorded
#'   execution. `"universe"` reports denominators only where the digest
#'   covers the full population hierarchy. A denominator the recorded
#'   scope cannot support is `NA`, never invented.
#' @param detail Resolution of the report: `"stage"` (one row per
#'   stage), `"pool"` (one row per selection pool and realization), or
#'   `"unit"` (one row per population unit, only for stages that
#'   retained a unit-level representation).
#'
#' @return A tibble. Its `scope` column states how complete the
#'   underlying representation is (`"eligible"`, `"universe"`,
#'   `"conditional"`, `"partial"`, or `"unknown"`).
#'
#'   For `detail = "stage"`, one row per stage with `stage`, `unit_level`,
#'   `scope`, `chance_kind`, `probabilities`, `storage`, `n_pools`, `n_capped`,
#'   `N`, `n_target`, `n_expected`, `n_certainty`, `n_moved`, `n_tied`,
#'   `n_realized`, and `take_rate`. `n_capped` counts the stage's pools whose
#'   `capped` is `TRUE` at `detail = "pool"`, and is `NA` when any of them is
#'   `NA`. Like `n_pools`, it counts pools without weighting, so in a preview it
#'   counts candidate pools. `n_moved` is the number of units an allocation
#'   method moved away from strata it saturated, which `n_target` no longer
#'   shows. A preview reports it, rolled up like `n_target`. It is `NA` for a
#'   stage without an allocation method and on a recorded digest, which does not
#'   keep it. `n_tied` counts the pools marked `tied` at `detail = "pool"`,
#'   without weighting, and is `NA` in the same cases. `n_certainty` adds up the
#'   pools' `n_certainty`, rolled up like `n_target`. A design that sets
#'   `reserve` in [draw()] adds `n_reserve`, the reserve units its pools list
#'   after their take, rolled up like `n_target`. `n_expected` and `n_realized`
#'   then count the whole list, take and reserve. A design that sets
#'   `variance_strata` in [stratify_by()] adds `n_variance_strata`, the variance
#'   strata holding units drawn outside certainty, read from the frame in a
#'   preview and from the sample's rows otherwise. It is `NA` for a stage that
#'   declares none, for a design restored with a receipt, which holds no rows,
#'   and when the grouping does not fit the frame.
#'
#'   For `detail = "pool"`, one row per selection pool and realization
#'   with `stage`, `pool_id`, `replicate`, `parent_unit`, `pool_key`, any
#'   stratum label columns, `N`, `n_target`, `n_expected`, `n_certainty`,
#'   `n_realized`, `scope`, `chance_status`, `chance` (the constant per-unit
#'   chance where one applies, `NA` otherwise), `take_rate`, `capped`, and
#'   `tied`, and `n_reserve` when the design sets `reserve`.
#'   `replicate` is `1` for an ordinary execution. `parent_unit` is the
#'   number of the unit of the stage above that holds the pool, with that
#'   stage's units numbered pool by pool, and `NA` on a first-stage pool.
#'   Pools with the same `parent_unit` lie in the same unit. `pool_key` names the
#'   pool in the frame's values, its parent path then its stratum, as the
#'   `pool_keys` field of a condition from [execute()] does. Only a
#'   preview can name pools, so it is `NA` on a recorded digest, and on a
#'   first-stage pool without strata. In a replicated execution, `pool_id`
#'   identifies the shared structural pool and the key is `stage`,
#'   `pool_id`, and `replicate`. Stratum columns are `NA` for stages that
#'   do not use them.
#'
#'   `capped` marks a pool that could not supply the executable target
#'   it was given. It is always `FALSE` on a random-size stage, and `NA`
#'   for a shortfall when no design is available to record which kind of
#'   stage it is. A stratum that an allocation method had already
#'   reduced to its population is `FALSE`, because `n_target` records
#'   the post-redistribution target. `execute()` reports that event as
#'   `samplyr_message_allocation_capped` or, when the stage takes
#'   everything within reach, `samplyr_warning_census` (see
#'   [execution_conditions]).
#'
#'   `n_certainty` counts the units of a pool whose chance is 1, so a
#'   pool taken whole counts all of its units. Before the draw it shows
#'   which pools a fixed-size PPS stage will take units from with
#'   certainty (see the certainty section of [draw()]). After the draw it
#'   comes from the stored chances or from the sample's `.certainty_k`
#'   column, and it is `NA` when neither is available. A stage drawn with
#'   replacement or minimum replacement has expected hits for chances, so
#'   it counts the units its certainty rule took, and is `NA` without a
#'   rule.
#'
#'   `tied` marks a pool whose allocated take was decided by a tie in the
#'   rounding: its remainder equals that of a stratum on the other side of
#'   the cut, and the rule in [stratify_by()] chose which got the extra
#'   unit. A preview reports it under an allocation method, and it is `NA`
#'   otherwise and on a recorded digest.
#'
#'   For `detail = "unit"`, one row per population unit of each stage
#'   that stored units, with `stage`, `pool_id`, `unit_id`,
#'   `unit_order`, `chance`, `is_certainty`, `n_descendants`,
#'   `is_selected`, and `n_hits`. Stages that stored only a constant or a
#'   chance distribution contribute no rows, and requesting such a stage
#'   explicitly is an error.
#'
#' @details
#' `take_rate` is `n_realized / N`, not an inclusion probability, and
#' the two differ for unequal-probability designs. `chance_kind` states
#' what the recorded chances mean: first-order inclusion probabilities
#' for without-replacement stages, expected hits for with-replacement
#' stages. `probabilities` is the stage's probability tier (see
#' [sample_columns]): `"exact"` when the recorded chances equal the
#' design's true first-order chances, `"approximate"` when the method
#' achieves them only to a documented approximation, and `NA` for
#' digests recorded before the field existed.
#'
#' The allocation columns distinguish three quantities:
#'
#' - `n_target` is the nominal count requested by the design, before
#'   execution-time population limits, probability capping, or
#'   certainty overflow. For a random-size design specified with
#'   `frac`, it is `N * frac` and may be fractional.
#' - `n_expected` is the sum of the final resolved inclusion
#'   probabilities or expected hits. Probability capping or other
#'   feasibility adjustments can make it differ from `n_target`.
#' - `n_realized` is the number of selected units or occurrences.
#'
#' The three often coincide for a feasible fixed-size design. Under
#' Bernoulli and Poisson sampling, `n_realized` varies around
#' `n_expected` and `n_target` keeps the nominal expectation.
#' `n_target` is `NA` only when no nominal count can be recovered, as
#' from an older digest or a method with unspecified target semantics.
#'
#' In a replicated execution, stage detail reports the realized
#' allocation when every replicate shares it, and `NA` for `n_realized`
#' and `take_rate` otherwise. Pool detail has one row per pool and
#' replicate even when the replicates agree, with population and design
#' columns repeated, so select one replicate before using it as a
#' next-round planning frame. Unit detail spans the stacked replicates:
#' `is_selected` marks units selected in at least one and `n_hits`
#' counts occurrences across all, so a without-replacement unit can show
#' `n_hits > 1`. The per-replicate trace is the `replicate` column of
#' the digest's selected units. A replicated multi-stage execution
#' records only the stage prefix every replicate shares, because
#' later-stage pools hang off each replicate's own selected parents, and
#' `frame_summary()` says so.
#'
#' A materialized occasion carries the digest of the realization it was
#' activated from: its master's, or, while the master's later stages are
#' drawn one occasion at a time, the master's stages and the pools of the
#' cohorts or periods it takes. A master whose panels hold several cohorts
#' records every cohort drawn so far, its pools keyed by the occasion the
#' cohort opened at. Stage detail then has a `cohort` column and one row
#' per cohort of a stage drawn by cohort, and pool detail a `cohort`
#' column. Both also have `n_excluded`, the units of the listing that the
#' cohort left out because earlier cohorts drew them (see
#' [panel_assignment]). These columns are absent otherwise.
#'
#' A digest whose sample was modified after execution (rows, weights,
#' or design columns changed) is reported as invalidated and refused.
#'
#' @section Previewing a design:
#' With `frame`, every selection pool is enumerated and every chance
#' resolved, but nothing is selected. An allocation can be inspected
#' before it is committed to, and a design restored from a file can be
#' checked against next occasion's frame. `n_realized` and `take_rate` are
#' `NA`, as are `is_selected` and `n_hits` at `detail = "unit"`. Every
#' other column, and the shape of the table, matches a recorded digest,
#' so the two are directly comparable.
#'
#' A frame of primary units can be previewed before the frames below it
#' exist. `frame_summary(design, frame, stages = 1)` checks the chances of
#' the first stage, certainty included, on a frame that lacks the cluster
#' or size variables of later stages.
#'
#' At `detail = "pool"`, a stage below a clustered stage reports one pool
#' per *candidate* parent, and its `n_target` is what that stage would
#' take **given that parent is selected**, such as how many households
#' to list in a selected cluster. At `detail = "stage"`, those pools are
#' rolled up weighted by the probability each parent is selected, so the
#' row reports the **expected** stage size rather than the total over
#' every candidate. A design taking 10 of 100 clusters and 5 units in
#' each reports `n_target = 50` at stage 2, not 500. With fixed stage
#' sizes this is also the exact size. Where per-parent takes vary (`frac`
#' over unequal clusters, for instance) the realized size varies around
#' it.
#'
#' Not every design can be previewed. A stage below a with-replacement
#' stage is refused, because the number of times each parent is hit is
#' random, and so is a design whose non-final stage selects elements,
#' which cannot be executed either.
#'
#' @examples
#' frame <- data.frame(
#'   id = 1:20,
#'   stratum = rep(c("A", "B"), each = 10)
#' )
#'
#' # Fixed-size allocation: target, expectation, and realization agree.
#' fixed <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3) |>
#'   execute(frame, seed = 42)
#' frame_summary(fixed)
#' allocation_columns <- c(
#'   "stage", "pool_id", "replicate", "stratum", "N",
#'   "n_target", "n_expected", "n_realized", "take_rate"
#' )
#' fixed_pools <- frame_summary(fixed, detail = "pool")
#' print(fixed_pools[allocation_columns], width = Inf)
#'
#' # The same report before anything is drawn: pass the frame instead.
#' # Nothing is selected and no random numbers are used, so an allocation
#' # can be checked before it is committed to.
#' planned <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3)
#' frame_summary(planned, frame)
#' print(
#'   frame_summary(planned, frame, detail = "pool")[allocation_columns],
#'   width = Inf
#' )
#'
#' # A short pool before drawing: one of three villages holds fewer
#' # households than the take of 4, and the preview names it.
#' villages <- data.frame(
#'   village = rep(c("v1", "v2", "v3"), c(6, 3, 8)),
#'   household = 1:17
#' )
#' two_stage <- sampling_design() |>
#'   add_stage("Villages") |>
#'   cluster_by(village) |>
#'   draw(n = 2) |>
#'   add_stage("Households") |>
#'   draw(n = 4)
#' frame_summary(two_stage, villages)[c("stage", "n_pools", "n_capped")]
#' short <- frame_summary(two_stage, villages, detail = "pool")
#' short[short$capped, c("stage", "pool_key", "N", "n_target")]
#'
#' # Random-size allocation: one scalar row per pool and replicate.
#' random_sample <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(frac = 0.3, method = "bernoulli", on_empty = "silent") |>
#'   execute(frame, seed = 42, reps = 3)
#' random_pools <- frame_summary(random_sample, detail = "pool")
#' print(random_pools[allocation_columns], width = Inf)
#'
#' # Probability capping can make the resolved expectation smaller
#' # than the nominal target.
#' pps_frame <- data.frame(id = 1:20, mos = c(100, rep(1, 19)))
#' capped <- sampling_design() |>
#'   draw(n = 5, method = "pps_poisson", mos = mos, on_empty = "silent") |>
#'   execute(pps_frame, seed = 42)
#' capped_pool <- frame_summary(capped, detail = "pool")
#' print(
#'   capped_pool[c("N", "n_target", "n_expected", "n_realized")],
#'   width = Inf
#' )
#'
#' # Full digests support anonymous unit-level inspection.
#' full <- sampling_design() |>
#'   draw(n = 5, method = "pps_brewer", mos = id) |>
#'   execute(frame, seed = 42, frame_digest = "full")
#' head(frame_summary(full, detail = "unit"))
#'
#' # Before drawing, the pools a PPS stage will take units from with
#' # certainty. Poura's largest urban EA holds more than 1/12 of its
#' # households, so 12 EAs drawn by size include it for sure.
#' poura <- subset(bfa_eas, commune == "Poura" & urban_rural == "Urban")
#' by_size <- sampling_design() |>
#'   draw(n = 12, method = "pps_systematic", mos = households)
#' frame_summary(by_size, poura, detail = "pool")[
#'   c("N", "n_target", "n_certainty")
#' ]
#'
#' @seealso [execute()], [validate_frame()]
#' @family diagnostics
#' @export
frame_summary <- function(
  x,
  frame = NULL,
  ...,
  stages = NULL,
  scope = c("eligible", "universe"),
  detail = c("stage", "pool", "unit")
) {
  check_keyword_args(enquos(...), c("stages", "scope", "detail"))
  scope <- with_error_class(
    rlang::arg_match(scope),
    "samplyr_error_summary_argument"
  )
  detail <- with_error_class(
    rlang::arg_match(detail),
    "samplyr_error_summary_argument"
  )

  # A supplied frame requests an ex-ante preview of the resolved design.
  exante <- !is_null(frame)
  if (exante) {
    design <- if (is_tbl_sample(x)) {
      get_design(x)
    } else if (is_sampling_design(x)) {
      x
    } else {
      abort_samplyr(
        "{.arg x} must be a {.cls sampling_design} or a {.cls tbl_sample}.",
        class = "samplyr_error_design_expected"
      )
    }
    depth <- if (!is_null(stages)) {
      max(normalize_stage_selector(
        stages,
        seq_along(design$stages),
        what = "stages of this design"
      ))
    }
    digest <- resolve_exante_digest(
      design,
      frame,
      depth = depth,
      call = current_env()
    )
    out <- frame_summary_report(
      x,
      digest,
      stages,
      scope,
      detail,
      exante = TRUE
    )
    return(frame_summary_variance_strata(out, design, detail, function(k) {
      stage_frame <- variance_strata_stage_frame(frame, k)
      if (is_null(stage_frame)) {
        NA_integer_
      } else {
        count_declared_variance_strata(design, k, stage_frame)
      }
    }))
  }

  if (is_tbl_sample(x)) {
    # One replicate filtered from a stack is reported as a sample of its own.
    x <- normalize_extracted_replicate(x)
    digest <- get_frame_digest(x)
    occasion <- sample_occasion(x)
    if (is_null(digest) && !is_null(occasion)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "The master it was materialized from records none, which a
                 master executed with {.code frame_digest = \"none\"} does
                 not.",
          "i" = "Pass {.arg frame} to report what the design would do
                 instead of what it did."
        ),
        class = "samplyr_error_no_digest"
      )
    }
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "It was executed with {.code frame_digest = \"none\"}.",
          "i" = "Pass {.arg frame} to report what the design would do
                 instead of what it did."
        ),
        class = "samplyr_error_no_digest"
      )
    }
  } else if (is_sampling_design(x)) {
    # Restored designs may carry the receipt digest for next-round planning.
    digest <- attr(x, "execution")$frame_digest
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "This design carries no execution receipt with a frame
           digest.",
          "i" = "Only designs restored by {.fn read_design} from a
                 file written from an executed sample carry one.",
          "i" = "Pass {.arg frame} to report what this design would do
                 against it, without executing."
        ),
        class = "samplyr_error_no_digest"
      )
    }
  } else {
    abort_samplyr(
      "{.arg x} must be a {.cls tbl_sample} produced by
       {.fn execute}, or a {.cls sampling_design} restored by
       {.fn read_design} with an execution receipt.",
      class = "samplyr_error_design_expected"
    )
  }
  if (identical(digest$status, "invalidated")) {
    abort_samplyr(
      c(
        "The frame digest on this sample is invalidated.",
        "x" = "The sample no longer matches its executed realization,
               so the digest no longer describes it.",
        "i" = "Re-run {.fn execute} to obtain a sample with a valid
               digest."
      ),
      class = "samplyr_error_digest_invalidated"
    )
  }

  out <- frame_summary_report(x, digest, stages, scope, detail, exante = FALSE)
  design <- if (is_tbl_sample(x)) get_design(x) else x
  rows <- is_tbl_sample(x) && length(sample_modifications(x)) == 0L
  frame_summary_variance_strata(out, design, detail, function(k) {
    counts <- if (rows) summary_variance_strata(x, design, k)
    if (is_null(counts)) NA_integer_ else counts$n_groups
  })
}

#' Add the count of declared variance strata to a stage report
#'
#' Only when the design declares them, as `n_reserve` follows `reserve`.
#' `count(k)` gives the count for stage k.
#' @noRd
frame_summary_variance_strata <- function(out, design, detail, count) {
  if (!identical(detail, "stage") || !design_declares_variance_strata(design)) {
    return(out)
  }
  out$n_variance_strata <- vapply(
    out$stage,
    function(k) {
      if (is_null(design$stages[[k]]$strata$variance_strata)) {
        NA_integer_
      } else {
        as.integer(count(k))
      }
    },
    integer(1)
  )
  out
}

#' Select the requested stages and format one digest at the requested detail
#'
#' Shared by the recorded and the ex-ante paths so a preview and a post-hoc
#' summary cannot drift in shape. `exante` is passed rather than inferred: an
#' ex-ante digest is `status = "complete"` with no selected trace and every
#' pool design-resolved, which a partial or empty realization can also
#' resemble, and only the caller knows which it built.
#' @noRd
frame_summary_report <- function(
  x,
  digest,
  stages,
  scope,
  detail,
  exante = FALSE
) {
  rlang::local_error_call(caller_env())
  stage_records <- digest$stages
  stage_ids <- vapply(stage_records, function(s) s$stage_id, integer(1))
  execution <- if (exante) {
    list()
  } else if (is_tbl_sample(x)) {
    attr(x, "metadata")
  } else {
    attr(x, "execution")
  }
  # A receipt of one replicate records the stack's reps beside it.
  n_reps <- execution$reps %||% 1L
  if (!is_null(execution[["replicate"]])) {
    n_reps <- 1L
  }
  replicate_ids <- seq_len(as.integer(n_reps))

  # Replicated digests share only the common stage prefix.
  dropped <- if (!exante && is_tbl_sample(x)) {
    setdiff(get_stages_executed(x), stage_ids)
  } else {
    integer(0)
  }
  replicated <- !exante && is_tbl_sample(x) && has_multiple_replicates(x)
  if (length(dropped) > 0 && is_null(stages)) {
    inform_samplyr(
      c(
        "The digest records {cli::qty(length(stage_ids))} stage{?s}
       {.val {stage_ids}} of the {length(get_stages_executed(x))}
       executed.",
        "i" = if (replicated) {
          "Later stages are replicate-specific, execute with
         {.code reps = 1} for a full-depth digest."
        } else {
          "The remaining stages are not part of this manifest."
        }
      ),
      class = "samplyr_message_digest_partial"
    )
  }

  if (!is_null(stages)) {
    unknown <- if (is.numeric(stages)) setdiff(stages, stage_ids) else integer()
    if (length(unknown) > 0 && replicated && any(unknown %in% dropped)) {
      abort_samplyr(
        c(
          "{.arg stages} names {cli::qty(length(unknown))}stage{?s}
           {.val {unknown}}, which {?is/are} not recorded in the frame
           digest.",
          "i" = "Recorded stages: {.val {stage_ids}}.",
          "i" = "Later stages are replicate-specific, execute with
                 {.code reps = 1} for a full-depth digest."
        ),
        class = "samplyr_error_stage_selector"
      )
    }
    stages <- normalize_stage_selector(
      stages,
      stage_ids,
      what = "stages recorded in the frame digest"
    )
    stage_records <- stage_records[stage_ids %in% stages]
  }

  # An unmodified sample still holds the rows its digest points at.
  recorded_sample <- if (
    !exante && is_tbl_sample(x) && length(sample_modifications(x)) == 0L
  ) {
    x
  }

  switch(
    detail,
    stage = frame_summary_stage(
      stage_records,
      scope,
      random_size = stage_random_size(x, stage_records),
      moved = attr(digest, "exante_pool_moved"),
      tied = attr(digest, "exante_pool_tied"),
      certain = attr(digest, "exante_pool_certain"),
      sample = recorded_sample,
      exante = exante
    ),
    pool = frame_summary_pool(
      stage_records,
      scope,
      replicate_ids,
      random_size = stage_random_size(x, stage_records),
      labels = attr(digest, "exante_pool_labels"),
      tied = attr(digest, "exante_pool_tied"),
      certain = attr(digest, "exante_pool_certain"),
      sample = recorded_sample,
      exante = exante
    ),
    unit = frame_summary_unit(
      stage_records,
      explicit = !is_null(stages),
      exante = exante
    )
  )
}

#' Sum that refuses to invent a total from incomplete parts
#' @noRd
sum_or_na <- function(values) {
  if (anyNA(values)) {
    return(NA_real_)
  }
  sum(as.double(values))
}

#' Does the recorded scope support a denominator under this basis?
#' @noRd
digest_scope_supports <- function(recorded, basis) {
  if (basis == "universe") {
    recorded == "universe"
  } else {
    recorded %in% c("eligible", "universe")
  }
}

#' Probability that each pool of each stage is reached
#'
#' An ex-ante digest enumerates a pool for every candidate parent, because no
#' selection has happened. Summing allocation quantities over all of them
#' answers a question nobody asked: with 10 of 100 clusters taking 5 each, the
#' unweighted total is 500, while the design draws 50. Weighting each pool by
#' the probability its parent is selected gives 50, which is what a stage roll
#' -up means ex ante.
#'
#' This is the faithful extension of the post-hoc rule rather than a new one.
#' There, allocation quantities sum over the pools the execution reached.
#' Here, over the pools it is expected to reach.
#'
#' The chain is a join, not a re-derivation: stage k's `units` table carries
#' the conditional chance of each unit, and stage k+1's `pools$parent_unit`
#' names the unit it hangs from. Every parent stage is a cluster stage (an
#' element parent is refused when the digest is built) and cluster stages
#' always retain their units, so the chain is always available.
#'
#' @return One numeric vector per stage, aligned with that stage's pools.
#' @noRd
exante_pool_weights <- function(stages) {
  weights <- vector("list", length(stages))
  parent_pi <- NULL
  for (k in seq_along(stages)) {
    s <- stages[[k]]
    pools <- s$pools
    w <- if (is_null(parent_pi)) {
      rep(1, nrow(pools))
    } else {
      # Unmatched parents contribute no weight.
      matched <- parent_pi[as.character(pools$parent_unit)]
      ifelse(is.na(matched), 0, matched)
    }
    weights[[k]] <- w

    # Carry each unit chance times its pool chance.
    parent_pi <- if (is_null(s$units)) {
      NULL
    } else {
      pool_w <- w[match(s$units$pool_id, pools$pool_id)]
      stats::setNames(s$units$chance * pool_w, s$units$unit_id)
    }
  }
  weights
}

#' @noRd
frame_summary_stage <- function(
  stages,
  scope,
  random_size = NULL,
  moved = NULL,
  tied = NULL,
  certain = NULL,
  sample = NULL,
  exante = FALSE
) {
  pool_weights <- if (exante) exante_pool_weights(stages) else NULL
  rows <- lapply(seq_along(stages), function(stage_pos) {
    s <- stages[[stage_pos]]
    pools <- s$pools
    rs <- if (is_null(random_size)) NA else random_size[[stage_pos]]
    capped <- capped_from_shortfall(
      as.double(pools$n_expected),
      as.double(pools$n_target),
      rs
    )
    pool_moved <- if (is_null(moved)) NA_real_ else moved[[s$stage_id]]
    pool_tied <- if (is_null(tied)) NA else tied[[s$stage_id]]
    # Weight ex-ante pools by parent selection chance.
    w <- if (is_null(pool_weights)) {
      as.numeric(pools$chance_status != "design_resolved")
    } else {
      pool_weights[[stage_pos]]
    }
    certainty <- pool_certainty_counts(s, certain, sample)
    # A stage drawn by cohort reports each cohort on its own row.
    groups <- if ("cohort" %in% names(pools)) {
      split(seq_len(nrow(pools)), pools$cohort)
    } else {
      list(seq_len(nrow(pools)))
    }
    pick <- function(v, i) if (length(v) == nrow(pools)) v[i] else v
    parts <- lapply(groups, function(i) {
      p <- pools[i, , drop = FALSE]
      wi <- pick(w, i)
      N <- if (identical(scope, "universe")) {
        if (identical(s$scope, "universe")) sum_or_na(p$N) else NA_real_
      } else if (digest_scope_supports(s$scope, scope)) {
        sum_or_na(p$N * wi)
      } else {
        NA_real_
      }
      # A preview has no realization to report or to divide by.
      n_realized <- if (exante) NA_real_ else sum_or_na(p$n_realized * wi)
      take_rate <- if (!is.na(N) && N > 0 && !is.na(n_realized)) {
        n_realized / N
      } else {
        NA_real_
      }
      tied_i <- pick(pool_tied, i)
      capped_i <- pick(capped, i)
      data.frame(
        stage = s$stage_id,
        cohort = if ("cohort" %in% names(p)) p$cohort[1L] else NA_integer_,
        unit_level = s$unit_level,
        scope = s$scope,
        chance_kind = s$chance_kind,
        probabilities = s$probabilities %||% NA_character_,
        storage = s$storage,
        n_pools = nrow(p),
        n_capped = if (anyNA(capped_i)) NA_integer_ else sum(capped_i),
        N = N,
        n_excluded = if ("n_excluded" %in% names(p)) {
          sum_or_na(p$n_excluded * wi)
        } else {
          NA_real_
        },
        n_target = sum_or_na(p$n_target * wi),
        n_reserve = if ("n_reserve" %in% names(p)) {
          sum_or_na(p$n_reserve * wi)
        } else {
          NA_real_
        },
        n_expected = sum_or_na(p$n_expected * wi),
        n_certainty = sum_or_na(pick(certainty, i) * wi),
        n_moved = sum_or_na(pick(pool_moved, i) * wi),
        # Counted like n_capped, without weighting.
        n_tied = if (all(is.na(tied_i))) NA_integer_ else sum(tied_i),
        n_realized = n_realized,
        take_rate = take_rate
      )
    })
    do.call(rbind, parts)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  if (all(is.na(out$cohort))) {
    out$cohort <- NULL
    out$n_excluded <- NULL
  }
  if (all(is.na(out$n_reserve))) {
    out$n_reserve <- NULL
  }
  as_tibble(out)
}

#' Which stages draw a random number of units
#'
#' `capped` compares the executable target with the population, and on a
#' random-size stage that comparison means something else entirely: a Poisson
#' pool reading `n_target = 40`, `n_expected = 21.3` has not run out of units,
#' it realizes around its target by construction. The design is the only place
#' that records which it is.
#'
#' A digest travels on its own and can be attached to a sample whose design is
#' shallower than the stages it records, so a stage the design does not reach
#' is unknown rather than an error.
#' @noRd
stage_random_size <- function(x, stages) {
  design <- if (is_tbl_sample(x)) {
    get_design(x)
  } else if (is_sampling_design(x)) {
    x
  } else {
    NULL
  }
  design_stages <- design$stages %||% list()

  vapply(
    stages,
    function(s) {
      id <- s$stage_id
      if (id < 1L || id > length(design_stages)) {
        return(NA)
      }
      spec <- design_stages[[id]]$draw_spec
      if (is_null(spec)) {
        return(NA)
      }
      is_random_size_method(spec)
    },
    logical(1)
  )
}

#' @noRd
frame_summary_pool <- function(
  stages,
  scope,
  replicate_ids = 1L,
  random_size = NULL,
  labels = NULL,
  tied = NULL,
  certain = NULL,
  sample = NULL,
  exante = FALSE
) {
  rows <- lapply(seq_along(stages), function(stage_idx) {
    s <- stages[[stage_idx]]
    rs <- if (is_null(random_size)) NA else random_size[[stage_idx]]
    pools <- s$pools
    # The digest is anonymous, so only a preview can name its pools.
    pool_key <- if (is_null(labels)) {
      rep(NA_character_, nrow(pools))
    } else {
      labels[[s$stage_id]]
    }
    pool_tied <- if (is_null(tied)) {
      rep(NA, nrow(pools))
    } else {
      tied[[s$stage_id]]
    }
    n_reps <- length(replicate_ids)
    pool_rows <- rep(seq_len(nrow(pools)), each = n_reps)
    row_reps <- rep(replicate_ids, times = nrow(pools))

    # Materialize stage by pool by replicate from one shared registry.
    selected <- s$selected
    if (exante) {
      # Use NA when nothing has been selected yet.
      n_realized <- rep(NA_real_, length(pool_rows))
    } else if (n_reps == 1L) {
      n_realized <- as.double(pools$n_realized)
    } else if (!is_null(selected) && "replicate" %in% names(selected)) {
      counts <- table(
        factor(selected$pool_id, levels = pools$pool_id),
        factor(selected$replicate, levels = replicate_ids)
      )
      n_realized <- as.double(as.vector(t(counts)))
    } else {
      # Support older common-count replicated digests.
      n_realized <- rep(as.double(pools$n_realized), each = n_reps)
    }

    supported <- digest_scope_supports(pools$scope, scope)
    if (identical(scope, "eligible")) {
      # An ineligible resolved pool has no take rate.
      supported <- supported & pools$chance_status != "design_resolved"
    }
    supported <- supported[pool_rows]
    take_rate <- ifelse(
      supported &
        !is.na(n_realized) &
        !is.na(pools$N[pool_rows]) &
        pools$N[pool_rows] > 0,
      n_realized / pools$N[pool_rows],
      NA_real_
    )
    chance <- if (
      identical(s$storage, "constant") && "chance" %in% names(pools)
    ) {
      as.double(pools$chance)
    } else {
      rep(NA_real_, nrow(pools))
    }
    out <- data.frame(
      stage = rep(s$stage_id, length(pool_rows)),
      pool_id = as.integer(pools$pool_id[pool_rows]),
      replicate = as.integer(row_reps),
      parent_unit = as.integer(pools$parent_unit[pool_rows]),
      cohort = if ("cohort" %in% names(pools)) {
        as.integer(pools$cohort[pool_rows])
      } else {
        NA_integer_
      },
      pool_key = pool_key[pool_rows],
      N = as.double(pools$N[pool_rows]),
      n_excluded = if ("n_excluded" %in% names(pools)) {
        as.double(pools$n_excluded[pool_rows])
      } else {
        NA_real_
      },
      n_target = as.double(pools$n_target[pool_rows]),
      n_reserve = if ("n_reserve" %in% names(pools)) {
        as.double(pools$n_reserve[pool_rows])
      } else {
        NA_real_
      },
      n_expected = as.double(pools$n_expected[pool_rows]),
      n_certainty = pool_certainty_counts(s, certain, sample)[pool_rows],
      n_realized = n_realized,
      scope = pools$scope[pool_rows],
      chance_status = pools$chance_status[pool_rows],
      chance = chance[pool_rows],
      take_rate = take_rate,
      # Derive capping from the post-cap expected count.
      capped = capped_from_shortfall(
        as.double(pools$n_expected[pool_rows]),
        as.double(pools$n_target[pool_rows]),
        rs
      ),
      tied = pool_tied[pool_rows]
    )
    strata <- s$strata %||% character(0)
    if (length(strata) > 0) {
      out <- cbind(out, pools[pool_rows, strata, drop = FALSE])
    }
    out
  })
  out <- bind_rows(rows)
  if (all(is.na(out$cohort))) {
    out$cohort <- NULL
    out$n_excluded <- NULL
  }
  if (all(is.na(out$n_reserve))) {
    out$n_reserve <- NULL
  }
  as_tibble(out)
}

#' Read a target shortfall as a population cap, given what is known about the
#' stage's size
#'
#' On a fixed-size stage a target the design could not honor is a cap. On a
#' random-size stage the same shortfall is the design's own arithmetic. When
#' the design is not available to say which, only the absence of a shortfall
#' is determinable, so a shortfall reports `NA` rather than guessing.
#' Scale-aware tolerance for comparing two allocation quantities
#'
#' Relative to the target, because a stratum taking 40,000 units carries more
#' floating-point noise than one taking 4. Floored so a zero target still has
#' a usable tolerance.
#' @noRd
shortfall_tolerance <- function(n_target) {
  eps <- sqrt(.Machine$double.eps)
  eps * pmax(1, abs(n_target))
}

#' @noRd
capped_from_shortfall <- function(n_expected, n_target, random_size) {
  # Allow floating-point differences between execution and preview.
  shortfall <- n_expected < n_target - shortfall_tolerance(n_target)
  if (isTRUE(random_size)) {
    return(rep(FALSE, length(shortfall)))
  }
  if (is.na(random_size)) {
    return(ifelse(shortfall, NA, FALSE))
  }
  shortfall
}

#' @noRd
frame_summary_unit <- function(stages, explicit, exante = FALSE) {
  rlang::local_error_call(caller_env())
  has_units <- vapply(
    stages,
    function(s) identical(s$storage, "units"),
    logical(1)
  )
  if (explicit && any(!has_units)) {
    no_units <- vapply(
      stages[!has_units],
      function(s) s$stage_id,
      integer(1)
    )
    abort_samplyr(
      c(
        "{cli::qty(length(no_units))}Stage{?s} {.val {no_units}} did not
         retain a unit-level representation.",
        "i" = "Their storage is a constant or a chance distribution;
               unit detail is unavailable, not inferred."
      ),
      class = "samplyr_error_digest_no_units"
    )
  }
  stages <- stages[has_units]
  rows <- lapply(stages, function(s) {
    units <- s$units
    hits <- integer(nrow(units))
    selected <- s$selected
    if (!is_null(selected) && nrow(selected) > 0) {
      counts <- table(selected$unit_id)
      pos <- match(as.character(units$unit_id), names(counts))
      hits <- ifelse(is.na(pos), 0L, as.integer(counts[pos]))
    }
    n_descendants <- if ("n_descendants" %in% names(units)) {
      as.integer(units$n_descendants)
    } else {
      rep(NA_integer_, nrow(units))
    }
    data.frame(
      stage = rep(s$stage_id, nrow(units)),
      pool_id = as.integer(units$pool_id),
      unit_id = as.integer(units$unit_id),
      unit_order = as.integer(units$unit_order),
      chance = as.double(units$chance),
      is_certainty = units$is_certainty,
      n_descendants = n_descendants,
      # A preview has no realized value.
      is_selected = if (exante) NA else hits > 0L,
      n_hits = if (exante) NA_integer_ else hits
    )
  })
  if (length(rows) == 0) {
    return(tibble::tibble(
      stage = integer(0),
      pool_id = integer(0),
      unit_id = integer(0),
      unit_order = integer(0),
      chance = double(0),
      is_certainty = logical(0),
      n_descendants = integer(0),
      is_selected = logical(0),
      n_hits = integer(0)
    ))
  }
  as_tibble(do.call(rbind, rows))
}
