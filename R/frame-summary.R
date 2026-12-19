#' Summarize the population structure recorded with a sample
#'
#' @description
#' `frame_summary()` reports the frame digest of an executed sample, the
#' record of the frames, selection pools, allocation and first-order values
#' of each stage at execution. The report remains available after the frame is no
#' longer at hand. With `frame`, it previews the same report for a design
#' before any unit is selected.
#'
#' The first-order value of a unit is its inclusion probability at a stage
#' drawn without replacement, and its expected number of hits at a stage
#' drawn with replacement or with minimum replacement. Both are expected
#' numbers of selections, the term used below for either. The column
#' `chance` contains this value.
#'
#' @param x A `tbl_sample` returned by [execute()] with a frame digest, or a
#'   `sampling_design` restored by [read_design()] from a file written from
#'   an executed sample. The execution receipt in that file contains the
#'   digest, so the next round can be planned without the frame or the
#'   sample. With `frame`, `x` can also be a `sampling_design` whose stages
#'   all end with [draw()], and a sample is previewed from its design.
#' @param frame Optional. A frame on which to preview the design, in a form
#'   that [execute()] accepts: one data frame for all stages, or a list of
#'   stage registers in stage order. No unit is selected, no random number
#'   is used, and `.Random.seed` is unchanged. See the section "Previewing a
#'   design".
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages An integer vector of stage numbers to report, or `NULL`,
#'   the default, for every recorded stage. With `frame`, only the stages up
#'   to the last one named are resolved, so the frame requires the variables
#'   of those stages only, as with `stages` in [execute()].
#' @param scope The population counted in `N` and in the realized sampling
#'   rates. With `"eligible"`, the default, the units eligible at the
#'   recorded execution. With `"universe"`, the whole population of the
#'   stage, where the digest covers it. A size that the digest cannot give
#'   is `NA`.
#' @param detail The level of the report: `"stage"` for one row per stage,
#'   `"pool"` for one row per selection pool and replicate, or `"unit"` for
#'   one row per population unit of the stages whose digest stores units.
#'
#' @return A tibble, with the columns given in the sections "Stage detail",
#'   "Pool detail" and "Unit detail". Its `scope` column is `"universe"`
#'   when the record covers the whole population of the stage, and
#'   `"eligible"` when it covers the units eligible at execution.
#'
#' @section Sample sizes:
#' Three columns give the size of a pool or a stage.
#'
#' - `n_target` is the size requested by the design, before the limits of
#'   the population, the capping of probabilities or the overflow of
#'   certainty units. With `frac`, it is `N * frac` and can be fractional.
#'   It is `NA` when the design gives no nominal size.
#' - `n_expected` is the sum of the expected numbers of selections, after
#'   capping. Capping can make it
#'   smaller than `n_target`.
#' - `n_realized` is the number of units selected, or of hits at a stage
#'   drawn with replacement.
#'
#' The three are often equal for a fixed-size design. Under Bernoulli and
#' Poisson sampling, `n_realized` varies around `n_expected`.
#' `realized_sampling_rate` is `n_realized / N`. It is not an inclusion
#' probability, and the two differ under unequal probabilities.
#'
#' @section Stage detail:
#' One row per stage, with these columns.
#'
#' \describe{
#'   \item{`stage`, `unit_level`}{The stage number, and whether its units
#'     are elements or clusters.}
#'   \item{`scope`}{The population covered by the record of the stage.}
#'   \item{`chance_kind`}{`"inclusion_probability"` or `"expected_hits"`.}
#'   \item{`probabilities`}{`"exact"` when the recorded values are the
#'     first-order values of the design, `"approximate"` when the method
#'     reaches them only approximately, as described in [sample_columns],
#'     and `NA` when the tier is not recorded.}
#'   \item{`storage`}{How the digest stores the values: `"constant"`, one
#'     value per pool, `"units"`, one value per unit, or `"quantiles"`, a
#'     distribution.}
#'   \item{`n_pools`, `n_capped`, `n_tied`}{The number of pools, of pools
#'     whose `capped` is `TRUE`, and of pools whose `tied` is `TRUE`, at
#'     `detail = "pool"`. In a preview they count candidate pools.
#'     `n_capped` is `NA` when `capped` is `NA` for a pool. `n_tied` is `NA`
#'     without an allocation method and on a recorded digest.}
#'   \item{`N`, `n_target`, `n_expected`, `n_realized`,
#'     `realized_sampling_rate`}{The sizes described in the section "Sample
#'     sizes".}
#'   \item{`n_certainty`}{The total of the pools' `n_certainty`.}
#'   \item{`n_moved`}{The number of units that an allocation method moved
#'     from the strata it allocated in full to other strata. It is `NA`
#'     without an allocation method and on a recorded digest.}
#'   \item{`n_reserve`}{With `reserve` in [draw()], the number of reserve
#'     units. `n_expected` and `n_realized` then count the main sample and
#'     the reserve together.}
#'   \item{`n_variance_strata`}{With `variance_strata` in [stratify_by()],
#'     the number of variance strata that contain units selected outside
#'     certainty, counted on the frame in a preview and on the rows of the
#'     sample otherwise. It is `NA` at a stage without variance strata, when
#'     it is read from the stored digest of a design restored from a file,
#'     and when the grouping does not match the frame.}
#' }
#'
#' Below the first stage, the sizes of a preview are the totals over the
#' candidate pools weighted by the probability that their parent unit is
#' selected, which gives the expected size of the stage.
#'
#' @section Pool detail:
#' One row per selection pool and replicate, with these columns.
#'
#' \describe{
#'   \item{`stage`, `pool_id`, `replicate`}{The key of the row.
#'     `replicate` is 1 without replicates.}
#'   \item{`parent_unit`}{The number of the unit of the stage above that
#'     contains the pool, with the units of that stage numbered pool by
#'     pool. It is `NA` at the first stage.}
#'   \item{`pool_key`}{The pool named by the values of the frame, its
#'     parent units, then its stratum, as in the `pool_keys` field of a
#'     condition raised by [execute()]. It is given in a preview only, and
#'     is `NA` for a first-stage pool without strata.}
#'   \item{Stratum columns}{The stratum of the pool, `NA` at a stage
#'     without strata.}
#'   \item{`N`, `n_target`, `n_expected`, `n_realized`,
#'     `realized_sampling_rate`}{The sizes described in the section "Sample
#'     sizes".}
#'   \item{`n_certainty`}{At a stage drawn without replacement, the number
#'     of units of the pool with inclusion probability 1, so a pool selected
#'     in full counts all its units. In a preview, it
#'     shows the pools in which a fixed-size PPS stage selects units with
#'     certainty, as described in [draw()]. After the draw, it is read from
#'     the stored values or from the `.certainty_k` column, and is `NA`
#'     when neither is available. At a stage drawn with replacement or with
#'     minimum replacement, it counts the units selected with certainty
#'     under the rule of the stage, and is `NA` without a rule.}
#'   \item{`scope`, `chance_status`}{The population covered, and the
#'     source of the values: `"executed"` for a pool of the realization,
#'     `"design_resolved"` for a pool not reached by the realization whose
#'     values were computed from the design.}
#'   \item{`chance`}{The expected number of selections of every unit of the
#'     pool when they share one, and `NA` otherwise.}
#'   \item{`capped`}{`TRUE` for a pool smaller than the sample size it was
#'     given. It is `FALSE` at a stage of random size, and `NA` when the
#'     digest does not record the kind of stage. It is also `FALSE` for a
#'     stratum that an allocation method already reduced to its population,
#'     because `n_target` is then the size after reallocation. [execute()]
#'     reports that case with a message, or with a warning when every unit
#'     within reach is selected, as described in [execution_conditions].}
#'   \item{`tied`}{`TRUE` for a pool whose allocated size was decided by a
#'     tie in the rounding: its remainder equals that of a stratum on the
#'     other side of the cut, and the rule described in [stratify_by()]
#'     chose the stratum that receives the extra unit. It is given in a
#'     preview with an allocation method, and is `NA` otherwise.}
#'   \item{`n_reserve`}{With `reserve` in [draw()], the number of reserve
#'     units of the pool.}
#' }
#'
#' @section Unit detail:
#' One row per population unit of each stage whose digest stores units,
#' with `stage`, `pool_id`, `unit_id`, `unit_order`, `chance`,
#' `is_certainty`, `n_descendants`, `is_selected` and `n_hits`. With
#' `frame_digest = "full"` in [execute()], a stage whose values differ
#' within a pool stores units. A stage stored as a constant or as a
#' distribution adds no row, and naming it in `stages` is an error.
#'
#' @section Replicates:
#' At `detail = "stage"`, `n_realized` and `realized_sampling_rate` are
#' given when every replicate has the same realized sizes, and are `NA`
#' otherwise. At `detail = "pool"`, each pool has one row per replicate,
#' with the population and design columns repeated, so keep one replicate
#' before using the table as a frame for the next round. At
#' `detail = "unit"`, `is_selected` is `TRUE` for a unit selected in at
#' least one replicate, and `n_hits` counts its selections over all
#' replicates, so it can exceed 1 at a stage without replacement. With
#' several stages, the digest records only the stages that every replicate
#' shares, because the pools of a later stage depend on the units selected
#' in each replicate, and `frame_summary()` gives a message.
#'
#' @section Digests of later stages and occasions:
#' When one frame is used for every stage, the digest of a later stage also
#' contains the pools not reached by the realization, with
#' `chance_status = "design_resolved"`, so the sizes for
#' `scope = "universe"` are complete without the frame. When a sample is
#' continued, the digest of the input sample is extended, and no digest is
#' recorded when the input has no valid digest. No digest is recorded for a
#' replicated execution of several phases or a replicated continuation.
#'
#' An occasion returned from a master contains the digest of the master.
#' When the later stages of the master are drawn one occasion at a time, it
#' contains the stages of the master and the pools of its cohorts or
#' periods. A master whose panels have several cohorts records every cohort
#' drawn so far. Stage and pool detail then have a `cohort` column, with one
#' stage row per cohort at a stage drawn by cohort, and an `n_excluded`
#' column, the number of units of the listing excluded because an earlier
#' cohort selected them, as described in [panel_assignment].
#'
#' The digest of a sample modified after execution, in its rows, weights or
#' design columns, is invalidated, and `frame_summary()` stops with an
#' error.
#'
#' @section Previewing a design:
#' With `frame`, every selection pool is listed and every first-order value
#' is computed, but no unit is selected, so an allocation can be checked before
#' the draw, and a design restored from a file can be checked against the
#' frame of the next occasion. `n_realized`, `realized_sampling_rate`,
#' `is_selected` and `n_hits` are `NA`. The other columns are those of a
#' recorded digest, so the two tables can be compared directly.
#'
#' A frame of primary units can be previewed before the frames of later
#' stages exist. `frame_summary(design, frame, stages = 1)` computes the
#' first-order values of the first stage, certainty units included, on a frame without
#' the cluster or size variables of later stages.
#'
#' At `detail = "pool"`, the pools of a stage below a clustered stage are
#' formed within each candidate parent unit, one per stratum of the stage.
#' The `n_target` of a pool is its size if the parent unit is selected,
#' such as the number of households to list in a selected cluster. At
#' `detail = "stage"`, these sizes are weighted by the probabilities of the
#' parent units. A design that selects 10 of 100 clusters and 5 units in
#' each has `n_target = 50` at stage 2, not 500. This is the realized size
#' when the stage above selects a fixed number of parent units and every
#' pool has the same fixed size and can supply it. Otherwise, as when the
#' sizes differ between parent units, with `frac` over clusters of unequal
#' sizes, or below a stage of random size, the realized size depends on the
#' parent units selected and varies around it.
#'
#' A preview requires every stage above the last stage reported to be drawn
#' without replacement, because the number of hits of a parent unit at a
#' stage drawn with replacement or with minimum replacement is random. Every stage above the last one
#' must also select clusters, as for [execute()].
#'
#' @examples
#' frame <- data.frame(
#'   id = 1:20,
#'   stratum = rep(c("A", "B"), each = 10)
#' )
#'
#' ## Fixed-size allocation: the three sizes are equal
#' fixed <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3) |>
#'   execute(frame, seed = 42)
#' frame_summary(fixed)
#' allocation_columns <- c(
#'   "stage", "pool_id", "replicate", "stratum", "N",
#'   "n_target", "n_expected", "n_realized", "realized_sampling_rate"
#' )
#' fixed_pools <- frame_summary(fixed, detail = "pool")
#' print(fixed_pools[allocation_columns], width = Inf)
#'
#' ## The same report before the draw, with the frame
#' planned <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3)
#' frame_summary(planned, frame)
#' print(
#'   frame_summary(planned, frame, detail = "pool")[allocation_columns],
#'   width = Inf
#' )
#'
#' ## A pool smaller than its sample size
#' # Village v2 has 3 households, and the design selects 4 in each village.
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
#' ## Random-size allocation: one row per pool and replicate
#' random_sample <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(frac = 0.3, method = "bernoulli", on_empty = "silent") |>
#'   execute(frame, seed = 42, reps = 3)
#' random_pools <- frame_summary(random_sample, detail = "pool")
#' print(random_pools[allocation_columns], width = Inf)
#'
#' ## Capping makes the expected size smaller than the target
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
#' ## Unit detail from a full digest
#' full <- sampling_design() |>
#'   draw(n = 5, method = "pps_brewer", mos = id) |>
#'   execute(frame, seed = 42, frame_digest = "full")
#' head(frame_summary(full, detail = "unit"))
#'
#' ## Certainty units of a PPS stage before the draw
#' # The largest urban EA of Poura has more than 1/12 of the households,
#' # so a sample of 12 EAs drawn by size selects it with certainty.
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
    # One replicate filtered from a stack is reported as a separate sample.
    x <- normalize_extracted_replicate(x)
    digest <- read_frame_digest(x)
    occasion <- sample_occasion(x)
    if (is_null(digest) && !is_null(occasion)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "It was returned from a master that has no frame digest.",
          "i" = "To preview the design instead, pass the frame as
                 {.arg frame}."
        ),
        class = "samplyr_error_no_digest"
      )
    }
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "It was executed with {.code frame_digest = \"none\"}.",
          "i" = "To preview the design instead, pass the frame as
                 {.arg frame}."
        ),
        class = "samplyr_error_no_digest"
      )
    }
  } else if (is_sampling_design(x)) {
    # Restored designs may have the receipt digest for next-round planning.
    digest <- attr(x, "execution")$frame_digest
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "This design has no execution receipt with a frame digest.",
          "i" = "A design restored by {.fn read_design} from a file written
                 from an executed sample contains one.",
          "i" = "To preview the design instead, pass the frame as
                 {.arg frame}."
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
        "The frame digest of this sample is invalidated.",
        "x" = "The rows, weights or design columns of the sample were
               modified after execution, so the digest no longer describes
               it.",
        "i" = "Execute the design again to obtain a sample with a valid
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
    if (is_null(counts)) NA_integer_ else counts$n_variance_strata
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
  # A receipt of one replicate also records the number of replicates.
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
          "The pools of later stages differ between replicates. For a
           digest of every stage, execute without {.arg reps}."
        } else {
          "The digest does not record the other stages."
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
          "i" = "The pools of later stages differ between replicates. For a
                 digest of every stage, execute without {.arg reps}."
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

  # An unmodified sample still contains the rows its digest refers to.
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

#' Sum that returns NA rather than a total from incomplete parts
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
#' An ex-ante digest has a pool for every candidate parent, because no selection
#' has taken place. A sum of allocation quantities over all of them is not the
#' expected sample size: with 10 of 100 clusters selected and 5 units in each,
#' the unweighted total is 500, whereas 50 units are selected under the design.
#' Weighting each pool by the probability that its parent is selected gives 50,
#' the expected total of the stage ex ante.
#'
#' This extends the rule after execution, where allocation quantities are
#' summed over the pools that the execution reached. Here they are summed
#' over the pools it is expected to reach.
#'
#' The chain is a join, not a second computation: the `units` table of stage
#' k has the conditional inclusion probability of each unit, and
#' `pools$parent_unit` of stage k+1 names its parent unit. Every parent stage
#' is a cluster stage (an element parent is rejected when the digest is
#' built), and the units of a cluster stage are always kept, so the chain is
#' always available.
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

    # Multiply each unit's probability by that of its pool.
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
    # Weight ex-ante pools by the selection probability of their parent.
    w <- if (is_null(pool_weights)) {
      as.numeric(pools$chance_status != "design_resolved")
    } else {
      pool_weights[[stage_pos]]
    }
    certainty <- pool_certainty_counts(s, certain, sample)
    # For a stage drawn by cohort, each cohort is reported on a separate row.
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
      realized_sampling_rate <- if (!is.na(N) && N > 0 && !is.na(n_realized)) {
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
        realized_sampling_rate = realized_sampling_rate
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

#' Which stages have a random number of units
#'
#' `capped` compares the executable target with the population, and at a
#' random-size stage that comparison has another meaning: a Poisson pool with
#' `n_target = 40` and `n_expected = 21.3` is not short of units, since its
#' realized size varies around the target by construction. Only the design
#' records which kind a stage is.
#'
#' A digest is stored separately and can be attached to a sample whose design
#' has fewer stages than it records, so a stage the design does not reach is
#' unknown rather than an error.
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

    # Build the stage by pool by replicate table from one shared registry.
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
      # An ineligible resolved pool has no realized sampling rate.
      supported <- supported & pools$chance_status != "design_resolved"
    }
    supported <- supported[pool_rows]
    realized_sampling_rate <- ifelse(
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
      realized_sampling_rate = realized_sampling_rate,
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

#' Scale-aware tolerance for comparing two allocation quantities
#'
#' Relative to the target, because a stratum with 40,000 units has more
#' rounding error than one with 4. Floored so that a zero target still has a
#' usable tolerance.
#' @noRd
shortfall_tolerance <- function(n_target) {
  eps <- sqrt(.Machine$double.eps)
  eps * pmax(1, abs(n_target))
}

#' Read a target shortfall as a population cap, given what is known about the
#' stage's size
#'
#' At a fixed-size stage, a target that cannot be reached is a cap. At a
#' random-size stage, the same shortfall follows from the design. When the
#' design does not indicate the kind of stage, only the absence of a
#' shortfall can be determined, so a shortfall gives `NA`.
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
        "{cli::qty(length(no_units))}The digest of stage{?s}
         {.val {no_units}} {cli::qty(length(no_units))}{?does/do} not store
         units.",
        "i" = "{cli::qty(length(no_units))}{?It stores/They store} one value
               per pool or the quantiles of the first-order values.",
        "i" = "With {.code frame_digest = \"full\"} in {.fn execute}, a
               stage whose first-order values differ within a pool stores the
               value of every unit. A stage with one value per pool is
               reported at {.code detail = \"pool\"}."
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
