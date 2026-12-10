## The systematic variance approximation

# One systematic sample does not identify its design variance. The SRSWOR
# approximation can fail under frame periodicity. Generic replicates also miss
# the original order and random start. Both export routes warn once.

#' Systematic stages whose variance is being approximated
#'
#' The three systematic methods: one systematic sample does not identify its
#' design variance, whatever formula stands in for it. `pps_systematic` is
#' exported with Brewer's approximation, which is as blind to frame order as
#' the simple random sampling one: on a frame whose period matches the
#' interval it gave 0.003 of the true variance, with intervals covering 9 %
#' of the time. `pps_systematic_mr` is exported with replacement, and on
#' such a frame every hit of a sample can carry the same value per unit of
#' size, which gives an estimated variance of zero. A census stage is
#' excluded, since a stage that took everything within reach contributes no
#' variance for the approximation to get wrong. So is a stage whose every
#' pool drew one unit, since that draw does not depend on the frame order.
#' A stage drawn with replacement is a census only when every unit it holds
#' was recorded as taken with certainty, which `sample` shows, since a take of
#' every unit counts draws there.
#'
#' `df` holds the rows the export reads, so a selected unit left empty below
#' counts by its zero row. A zero row is a selection only above its record's
#' stage (`zero_from`, see `export_rows()`), and each stage reads it so.
#' @param sample The sample `df` comes from, or `NULL` when there is none.
#' @noRd
systematic_approximated_stages <- function(
  design,
  stages_executed,
  df,
  phase = NULL,
  sample = NULL
) {
  certain <- if (is_tbl_sample(sample)) {
    phase_wr_stages_certain(sample, design, stages_executed)
  } else {
    integer(0)
  }
  zero_from <- attr(df, "zero_from")
  if (!is_null(zero_from) && length(zero_from) != nrow(df)) {
    abort_internal("`zero_from` does not match the rows.")
  }
  affected <- vapply(
    stages_executed,
    function(stage_idx) {
      if (!is_systematic_draw(design$stages[[stage_idx]]$draw_spec)) {
        return(FALSE)
      }
      if (!is_null(zero_from)) {
        df <- vctrs::vec_slice(df, is.na(zero_from) | zero_from > stage_idx)
        if (nrow(df) == 0L) {
          return(FALSE)
        }
      }
      # A stage read in pooled variance strata is read with replacement.
      if (stage_all_collapsed(df, design, stage_idx)) {
        return(FALSE)
      }
      # A census has nothing to approximate. Under minimum replacement only a
      # stage of certainty units is one, not a probability of 1 or more.
      if (
        !is_multi_hit_method(design$stages[[stage_idx]]$draw_spec) &&
          spec_stage_census(df, stage_idx)
      ) {
        return(FALSE)
      }
      if (stage_idx %in% certain) {
        return(FALSE)
      }
      !systematic_takes_one_per_pool(design, stage_idx, df)
    },
    logical(1)
  )

  lapply(stages_executed[affected], function(stage_idx) {
    label <- design$stages[[stage_idx]]$label
    draw <- design$stages[[stage_idx]]$draw_spec
    list(
      stage = stage_idx,
      phase = phase,
      method = draw$method,
      # A registered systematic method is approximated as pps_systematic.
      unequal = identical(draw$method, "pps_systematic") ||
        identical(draw$method_variance, "systematic"),
      name = if (is_null(label)) {
        paste("stage", stage_idx)
      } else {
        paste0("stage ", stage_idx, " (", label, ")")
      }
    )
  })
}

#' Does every pool of a systematic stage hold one drawn unit?
#'
#' A single random start takes unit i with chance x_i / X whatever the
#' order, which is a draw of one proportional to size, so the frame order
#' plays no part. Pools taken whole, such as the stratum of certainty units,
#' are left out.
#' @noRd
systematic_takes_one_per_pool <- function(design, stage_idx, df) {
  spec <- export_stage_spec(df, design, seq_len(stage_idx))
  pools <- spec_pool_units(spec, seq_len(stage_idx))[[as.character(stage_idx)]]
  drawn <- pools$n_units[!pools$census]
  length(drawn) > 0L && all(drawn == 1L)
}

#' Tell the caller once, unless they have said they know
#'
#' The two exports approximate a systematic stage by different means, so the
#' condition names the estimator actually in use. What they share is the
#' cause, the argument that settles it, and the condition class.
#' @noRd
check_systematic_variance <- function(
  stages,
  choice,
  approximation = c(
    "srswor",
    "generic_replicates",
    "ultimate_cluster",
    "sd1",
    "sd2"
  ),
  fn_name = "as_svydesign",
  call = caller_env()
) {
  if (length(stages) == 0 || identical(choice, "approximate")) {
    return(invisible(NULL))
  }
  approximation <- with_error_class(
    rlang::arg_match(approximation),
    "samplyr_error_internal"
  )
  named <- vapply(
    stages,
    function(s) {
      if (is_null(s$phase)) s$name else paste0(s$name, ", phase ", s$phase)
    },
    character(1)
  )

  mr_note <- if (
    any(vapply(
      stages,
      function(s) {
        identical(s$method, "pps_systematic_mr")
      },
      logical(1)
    ))
  ) {
    c(
      "i" = "On such a frame the with-replacement variance of
             {.val pps_systematic_mr} can be exactly zero."
    )
  }
  estimator <- if (
    approximation %in% c("srswor", "ultimate_cluster", "sd1", "sd2")
  ) {
    per_stage <- vapply(
      stages,
      function(s) {
        what <- if (approximation %in% c("sd1", "sd2")) {
          paste0(
            "successive differences (",
            toupper(approximation),
            ") in the sampler's order"
          )
        } else if (
          identical(approximation, "ultimate_cluster") ||
            identical(s$method, "pps_systematic_mr")
        ) {
          "a with-replacement approximation"
        } else if (isTRUE(s$unequal)) {
          "Brewer's approximation"
        } else {
          "a simple random sampling approximation"
        }
        paste(what, "for", s$name)
      },
      character(1)
    )
    c(
      "x" = "{.fn {fn_name}} is using {per_stage}.",
      "i" = "{cli::qty(length(named))}The approximation{?s} {?is/are} close
             when the frame order is unrelated to the outcome. {?It
             overstates/They overstate} the variance when the order follows a
             trend, and can understate it severely when the frame has a period
             that matches the sampling interval. See
             {.topic variance_estimation}.",
      mr_note
    )
  } else {
    c(
      "x" = "{.fn {fn_name}} is building generic replicate weights for
             {cli::qty(length(named))}{?it/them}. They resample the realized
             sample and do not reproduce the systematic selection mechanism
             or its dependence on frame order.",
      "i" = "They share the errors of the linearization approximations, and
             can understate the variance severely when the frame has a period
             that matches the sampling interval. See
             {.topic variance_estimation}."
    )
  }

  bullets <- c(
    "{cli::qty(length(named))}{?A stage/Stages} of this design used
     systematic selection: {named}.",
    estimator,
    "i" = "Use {.code systematic_variance = \"approximate\"} to accept the
           approximation, or {.code \"error\"} to refuse it."
  )

  if (identical(choice, "error")) {
    abort_samplyr(
      bullets,
      class = "samplyr_error_systematic_variance",
      call = call
    )
  }
  warn_samplyr(bullets, class = "samplyr_warning_systematic_variance")
  invisible(NULL)
}

#' Leave the decision on the exported object
#'
#' A survey design object carries no sign of which variance model produced it,
#' so what was approximated and whether the caller had said they knew is
#' recorded where a later reader can find it.
#' @noRd
record_systematic_variance <- function(result, stages, choice, approximation) {
  # Each systematic method is approximated differently.
  per_stage <- vapply(
    stages,
    function(s) {
      if (identical(approximation, "srswor") && isTRUE(s$unequal)) {
        "brewer"
      } else if (
        identical(approximation, "srswor") &&
          identical(s$method, "pps_systematic_mr")
      ) {
        "with_replacement"
      } else {
        approximation
      }
    },
    character(1)
  )
  attr(result, "samplyr_systematic_variance") <- list(
    approximation = if (length(stages) > 0) per_stage else NULL,
    stages = vapply(stages, function(s) s$name, character(1)),
    acknowledged = choice
  )
  result
}
