#' The rows of a single stage selected with probability 1
#'
#' Such a row adds no variance, since nothing is drawn below it. Below a
#' later stage, `flag_probability_one()` converts it as a certainty unit
#' instead. A first stage drawn with replacement has no such rows.
#' @noRd
single_stage_whole_rows <- function(spec) {
  first <- spec$stage[[1]]
  if (
    length(spec$stages) > 1L ||
      identical(first$kind, "wr") ||
      is_null(first$prob)
  ) {
    return(logical(0))
  }
  is_certainty_probability(first$prob)
}

#' Keep the self-representing rows at their full weight in every replicate
#'
#' survey marks a row self-representing when its first-stage stratum is a
#' census, and excludes it from the replicate estimates. The export states
#' this in the replicate weights instead: the mark is removed and the rows of
#' `sure` keep their full weight in every replicate. The replicate estimates
#' then include the same rows as the full-sample estimate, as `mse = TRUE`
#' requires, and the variance of a stage drawn below a census first stage is
#' kept. Each type resamples its strata independently, so this removes the
#' variance of the strata of `sure` only.
#' @noRd
hold_self_representing <- function(design, sure) {
  design$selfrep <- NULL
  if (!any(sure)) {
    return(design)
  }
  # A census has zero variance for every type.
  if (all(sure)) {
    return(zero_variance_svrep(
      design$variables,
      design$pweights,
      design$type,
      design$mse,
      replicates = ncol(design$repweights)
    ))
  }
  analysis <- as.matrix(stats::weights(design, type = "analysis"))
  analysis[sure, ] <- design$pweights[sure]
  design$repweights <- analysis
  design$combined.weights <- TRUE
  design
}

#' Two replicate columns at the full-sample weights for a design with none
#'
#' The jackknife gives a census no replicate column, whereas sharing and
#' calibration require one. Columns at the full-sample weights deviate by
#' zero, so the variance stays zero. There are two of them, because
#' compressed weights require two columns to keep a matrix.
#' @noRd
pad_zero_width_replicates <- function(design) {
  if (ncol(design$repweights) > 0L) {
    return(design)
  }
  zero_variance_svrep(
    design$variables,
    stats::weights(design, "sampling"),
    design$type,
    design$mse
  )
}

#' The `mse` survey's conversion would use
#' @noRd
replicate_mse <- function(dots) {
  dots$mse %||% getOption("survey.replicates.mse", FALSE)
}

#' Stop with an error for the export of a sample with no selected unit
#'
#' A random-size draw accepted under `on_empty = "warn"` or `"silent"` can
#' return no row. Its estimate is zero, and one empty realization has no
#' data to estimate a variance from, so no survey design describes it.
#' Shared weights with no target row are exported from their source, which
#' has rows, and a sample whose selected units all have no rows below them
#' is exported with a zero row for each.
#' @noRd
check_sample_not_empty <- function(x, fn_name, call = caller_env()) {
  if (
    nrow(x) > 0L ||
      identical(sample_weight_contract(x), "shared") ||
      length(sample_empty_parents(x)) > 0L
  ) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot export a sample with no rows.",
      "x" = "The selection is empty, which is a valid realization of a
             random-size design. The estimate of every total is zero, and no
             variance can be estimated.",
      "i" = "Check {.code nrow()} before analyzing one realization. Over
             repeated executions, count an empty one as an estimate of
             zero."
    ),
    class = "samplyr_error_survey_empty_sample",
    call = call
  )
}

#' A replicate design of zero variance, labeled with its type
#'
#' Built as type `"other"`, which takes the scale and replicate scales given
#' here, whereas BRR has a fixed scale. Only the label then names the type.
#' Every column is at the full-sample weights. There are `replicates` of them,
#' so a design asked for a number of replicates has that many and its columns
#' can be matched with another export's. There are two when no number was asked
#' for, because compressed weights require two columns to keep a matrix.
#' @noRd
zero_variance_svrep <- function(
  variables,
  weights,
  type,
  mse,
  replicates = NULL
) {
  replicates <- max(2L, as.integer(replicates %||% 2L))
  design <- survey::svrepdesign(
    variables = variables,
    repweights = matrix(weights, length(weights), replicates),
    weights = weights,
    combined.weights = TRUE,
    type = "other",
    scale = 1,
    rscales = rep(1, replicates),
    mse = isTRUE(mse)
  )
  design$type <- type
  design
}

#' Store replicate weights compressed
#'
#' By default `survey::calibrate()`, `survey::postStratify()` and
#' `survey::rake()` keep the storage of the replicate weights and expect them
#' compressed. A design built with `survey::svrepdesign()`, or the multistage
#' rescaled bootstrap of `survey::as.svrepdesign()`, has a plain matrix.
#' Compressing keeps every weight. It requires two distinct rows, so a design
#' whose rows are all the same keeps its matrix. An explicit
#' `compress = FALSE` keeps the plain matrix.
#' @noRd
compress_replicate_weights <- function(design, compress = TRUE) {
  weights <- design$repweights
  if (
    isFALSE(compress) ||
      !is.matrix(weights) ||
      inherits(weights, "repweights_compressed") ||
      nrow(unique(weights)) < 2L
  ) {
    return(design)
  }
  survey::compressWeights(design)
}

#' Does a first-stage correction reach the later stages' variance?
#'
#' JK1, JKn and the bootstrap multiply the variation between the first-stage
#' units by one minus the first-stage sampling fraction. That variation also
#' includes the variance added by the later stages, to which no first-stage
#' correction applies. A later stage at which every unit is selected adds no
#' variance.
#' @noRd
first_stage_fpc_scales_later_stages <- function(svydesign_obj, spec, type) {
  if (
    !type %in% c("auto", "JK1", "JKn", "bootstrap") ||
      needs_first_stage_rebuild(spec, type) ||
      length(spec$stage) < 2L
  ) {
    return(FALSE)
  }
  popsize <- svydesign_obj$fpc$popsize
  !is_null(popsize) &&
    any(is.finite(popsize[, 1])) &&
    !all(vapply(spec$stage[-1], `[[`, logical(1), "census"))
}

#' Replicates of the ultimate-cluster design
#'
#' The first-stage types resample the stage-1 units of
#' `as_svydesign(x, stages = 1)`, so the correction is omitted by design and
#' no warning is issued. A unit selected with probability 1 with no rows below
#' it is excluded from the resampling and keeps its weight, so no infinite
#' correction is passed for the other units.
#' @noRd
build_stage1_svrepdesign <- function(
  x,
  stages,
  type,
  systematic_variance,
  ...,
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (length(stages) > 1L || type %in% c("rwyb", "mrbbootstrap")) {
    abort_samplyr(
      c(
        "{.code stages = 1} can be used only with the generic replicate types,
         which resample stage-1 units.",
        "i" = "{.val mrbbootstrap} and {.val rwyb} resample every stage, and no
               form of them is available for the first stages only.",
        "i" = "{.fn as_svydesign} accepts {.code stages = 1:k}."
      ),
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  design <- get_design(x)
  executed <- get_stages_executed(x)
  preview_units <- stage_export_units(
    export_rows(
      x,
      design,
      executed,
      below_certain = TRUE,
      notify = FALSE
    ),
    design,
    executed,
    stages,
    notify = FALSE
  )
  checked_stages <- unique(c(stages, preview_units$active_below_stage))
  if (
    any(vapply(
      checked_stages,
      function(i) {
        identical(survey_stage_kind(design$stages[[i]]$draw_spec), "rs_poisson")
      },
      logical(1)
    ))
  ) {
    abort_problem(poisson_replicates_problem(subset = TRUE), call = call)
  }
  systematic_stages <- stage_export_systematic_stages(
    x,
    design,
    executed,
    stages,
    below_certain = TRUE
  )
  check_systematic_variance(
    systematic_stages,
    systematic_variance,
    approximation = "generic_replicates",
    fn_name = "as_svrepdesign"
  )
  pps_safe_types <- c("subbootstrap", "mrbbootstrap")
  svy <- build_singlephase_svydesign(
    x,
    dots = list(),
    nest = TRUE,
    relax_pps_for_bootstrap = type %in% pps_safe_types,
    check_lonely = FALSE,
    stages = stages,
    below_certain = TRUE
  )
  units <- stage_export_units(
    export_rows(
      x,
      design,
      executed,
      below_certain = TRUE,
      notify = FALSE
    ),
    design,
    executed,
    stages
  )
  spec <- units$spec
  if (identical(type, "JK1") && any(units$apart)) {
    abort_samplyr(
      c(
        "{.code type = \"JK1\"} requires an unstratified first stage, and the
         first stage of this sample is stratified in the replicate design.",
        "i" = "Each unit selected with certainty forms a separate stratum
               there.",
        "i" = "Use {.code type = \"JKn\"}, which {.code type = \"auto\"} gives
               for this sample."
      ),
      class = "samplyr_error_svrep_conversion_failed",
      call = call
    )
  }
  result <- tryCatch(
    if (any(units$census)) {
      spec$stage[[1]]$certainty <- units$census
      # The advice is for the export of every stage.
      warn_certainty_lower_wr(
        svrep_from_first_stage(svy, spec, type, ...),
        type,
        every_stage_hint(
          design,
          flag_probability_one(export_stage_spec(
            export_rows(
              x,
              design,
              executed,
              below_certain = TRUE,
              notify = FALSE
            ),
            design,
            executed
          ))
        )
      )
    } else {
      survey_as_svrepdesign(svy, type = type, ...)
    },
    error = function(e) {
      abort_svrep_conversion_failed(e, call)
    }
  )
  record_systematic_variance(
    result,
    systematic_stages,
    systematic_variance,
    "generic_replicates"
  )
}

#' The replicate types that use every stage, as advice for a design
#'
#' `"mrbbootstrap"` is named only when it would replicate the export. Given
#' the export's `spec`, that is the test `as_svrepdesign()` applies.
#' Without it, only the design's stages are read.
#' @noRd
every_stage_hint <- function(design, spec = NULL) {
  refused <- if (is_null(design)) {
    TRUE
  } else if (!is_null(spec)) {
    !is_null(mrbbootstrap_refusal(spec, design))
  } else {
    any(vapply(
      design$stages,
      function(stage) {
        stage_unequal_wor(stage$draw_spec)
      },
      logical(1)
    ))
  }
  if (refused) {
    "{.val rwyb} uses the probabilities of every stage, and {.fn as_svydesign}
     gives the linearized variance."
  } else {
    "{.val mrbbootstrap} and {.val rwyb} use the probabilities of every stage,
     and {.fn as_svydesign} gives the linearized variance."
  }
}

#' Stop with an error for designs outside the multistage rescaled bootstrap
#'
#' The method has one sampling fraction per stratum and stage, so it does not
#' apply to a stage drawn with unequal probabilities without replacement. It
#' resamples `floor(n / 2)` units of a stratum, none of a stratum of one unit,
#' and the stages below that stratum are then not resampled. For a unit
#' selected with probability 1 alone in its stratum, the replicates would not
#' include the variance of the selection inside it.
#' @noRd
check_mrbbootstrap_supported <- function(spec, design, call = caller_env()) {
  rlang::local_error_call(call)
  refusal <- mrbbootstrap_refusal(spec, design)
  if (is_null(refusal)) {
    return(invisible(NULL))
  }
  entry <- refusal$entry
  if (identical(refusal$reason, "unequal")) {
    abort_samplyr(
      c(
        "{.code type = \"mrbbootstrap\"} cannot replicate {entry$name},
         drawn with {.val {entry$method}}.",
        "x" = "survey's multistage rescaled bootstrap requires one sampling
               fraction per stratum, and a stage drawn with unequal
               probabilities without replacement has none, so the variance
               would depend on the order of the rows.",
        "i" = "{.val rwyb} uses the probabilities of every stage. The generic
               types treat the first stage as drawn with replacement, and {.fn
               as_svydesign} gives the linearized variance."
      ),
      class = "samplyr_error_svrep_conversion_failed"
    )
  }
  abort_samplyr(
    c(
      "{.code type = \"mrbbootstrap\"} cannot replicate a unit selected with
       certainty at {entry$name} that is alone in its stratum.",
      "x" = "survey's multistage rescaled bootstrap resamples half the units of
             a stratum, and none in a stratum of one unit, whose lower stages
             are then left out, so the variance of the sampling inside that
             unit would be lost.",
      "i" = "{.val bootstrap}, {.val JKn} and {.val subbootstrap} resample the
             next-stage units of a unit selected with certainty, {.val rwyb}
             uses the probabilities of every stage, and {.fn as_svydesign}
             gives the linearized variance."
    ),
    class = "samplyr_error_svrep_conversion_failed"
  )
}

#' Stop with an error for a survey resampling type on a stage with collapsed
#' and corrected rows
#'
#' A unit read in collapsed variance strata has a sampling fraction of 0. With
#' any stratum that keeps a fraction, certainty units included, the jackknife
#' and bootstrap conversions do not apply, because they require a correction
#' for every stratum or for none. For a stage whose units are all in collapsed strata, the
#' correction is dropped and the stage is accepted. The rescaled bootstraps read
#' the fraction themselves.
#' @noRd
check_collapsed_survey_route <- function(
  spec,
  design,
  type,
  call = caller_env()
) {
  if (!type %in% c("auto", "JK1", "JKn", "bootstrap")) {
    return(invisible(NULL))
  }
  first <- spec$stage[[1]]
  collapsed <- first$strata$collapsed %||% FALSE
  if (!any(collapsed) || all(collapsed)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.code type = \"{type}\"} cannot replicate {stage_token(design,
       first$stage)}, where some strata are collapsed into variance strata and
       others keep their finite population correction.",
      "x" = "survey's resampling requires one form of sampling fraction per
             stage, and the collapsed strata have none.",
      "i" = "{.val fay_gen_rep}, {.val gen_boot}, the rescaled bootstraps and
             {.fn as_svydesign} accept both kinds of strata in one stage."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' Warn about a replicate argument that the type does not use
#'
#' survey ignores `replicates` under the jackknife, and `fay.rho` under the
#' jackknife and the bootstraps. `fay.rho = 0` is survey's default and gives no
#' warning.
#' @noRd
warn_replicate_argument_ignored <- function(type, args) {
  jackknife <- type %in% c("auto", "JK1", "JKn")
  ignored <- c(
    if (jackknife && !is_null(args[["replicates"]])) "replicates",
    if (
      (jackknife || type %in% bootstrap_types) &&
        !is_null(args[["fay.rho"]]) &&
        !identical(as.numeric(args[["fay.rho"]]), 0)
    ) {
      "fay.rho"
    }
  )
  if (length(ignored) == 0L) {
    return(invisible(NULL))
  }
  warn_samplyr(
    c(
      "{.arg {ignored}} {?is/are} ignored under {.code type = \"{type}\"}.",
      if ("replicates" %in% ignored) {
        c(
          "i" = "This type is a jackknife, whose number of replicates is the
                 number of resampled units. For a chosen number, use a bootstrap
                 type, such as {.code type = \"bootstrap\"}."
        )
      },
      if ("fay.rho" %in% ignored) {
        c("i" = "{.arg fay.rho} applies to {.code type = \"Fay\"}.")
      }
    ),
    class = "samplyr_warning_replicate_argument_ignored"
  )
}

#' Rows of an exported design in a stratum with a single sampled unit
#'
#' A stratum whose population is one unit is a census and has no variance to
#' estimate, so its row is not counted.
#' @noRd
single_unit_rows <- function(design, stage) {
  single <- design$fpc$sampsize[, stage] == 1
  if (!is_null(design$fpc$popsize)) {
    single <- single & design$fpc$popsize[, stage] != 1
  }
  single
}

#' survey's bootstrap types
#' @noRd
bootstrap_types <- c("bootstrap", "subbootstrap", "mrbbootstrap")

#' Convert a linearized design with survey::as.svrepdesign()
#'
#' Every route converts its design here, so the check of single units applies to
#' the design that survey resamples. The bootstraps resample the units within
#' each stratum, and a stratum of one sampled unit adds no variance or gives
#' missing weights, regardless of `survey.lonely.psu`. The multistage bootstrap
#' reads every stage, the others the first stage only.
#' @noRd
survey_as_svrepdesign <- function(design, type, ...) {
  if (type %in% bootstrap_types) {
    n_stages <- ncol(design$fpc$sampsize)
    stages <- if (identical(type, "mrbbootstrap")) seq_len(n_stages) else 1L
    for (k in stages) {
      single <- single_unit_rows(design, k)
      if (any(single)) {
        abort_bootstrap_singletons(
          type,
          n_lonely = length(unique(design$strata[single, k]))
        )
      }
    }
  }
  replicated <- survey::as.svrepdesign(design, type = type, ...)
  if (identical(type, "bootstrap")) {
    warn_bootstrap_scale(design)
  }
  replicated
}

#' Factor that survey's bootstrap applies to the variance of each stratum
#'
#' `survey::bootweights()` uses one scale for all strata, the inverse of
#' 1 - mean(1 / n), where a stratum with `n` sampled units requires
#' n / (n - 1). With population sizes, it draws the `n` units without
#' replacement from a population of `N` copies of the sampled units, which
#' multiplies the variance by N / (N - 1), and reduces it when `N` is not a
#' multiple of `n` and the numbers of copies differ. The factor is an
#' expectation over the units that receive the additional copy.
#' @param n Number of sampled units of each stratum.
#' @param N Population size of each stratum, `NULL` when the units are read as
#'   drawn with replacement.
#' @return The factor of each stratum, `NA` for a census stratum.
#' @noRd
bootstrap_scale_factors <- function(n, N = NULL) {
  out <- (1 - 1 / n) / (1 - mean(1 / n))
  if (is_null(N)) {
    return(out)
  }
  extra <- (N %% n) / n
  uneven <- extra * (1 - extra) * n^2 / ((n - 1) * N^2)
  out <- out * N / (N - 1) * (1 - uneven)
  out[n >= N] <- NA_real_
  out
}

#' State the strata where survey's bootstrap changes the variance
#'
#' @inheritParams bootstrap_scale_factors
#' @return `NULL` when every factor is within 5 percent of one, otherwise a
#'   phrase with the smallest and the largest factor.
#' @noRd
bootstrap_scale_text <- function(n, N = NULL) {
  factors <- bootstrap_scale_factors(n, N)
  if (!any(abs(factors - 1) > 0.05, na.rm = TRUE)) {
    return(NULL)
  }
  ends <- c(which.min(factors), which.max(factors))
  phrases <- sprintf(
    "by about %.2f in a stratum with %d sampled units",
    factors[ends],
    as.integer(n[ends])
  )
  paste(unique(phrases), collapse = " and ")
}

#' Warn that survey's bootstrap does not scale each stratum
#'
#' @param design The linearized design that survey resampled.
#' @noRd
warn_bootstrap_scale <- function(design) {
  strata <- !duplicated(design$strata[[1]])
  text <- bootstrap_scale_text(
    design$fpc$sampsize[strata, 1],
    design$fpc$popsize[strata, 1]
  )
  if (is_null(text)) {
    return(invisible(NULL))
  }
  other <- if (is_null(design$fpc$popsize)) "subbootstrap" else "mrbbootstrap"
  warn_samplyr(
    c(
      "{.code type = \"bootstrap\"} multiplies the variance {text}.",
      "i" = "survey's bootstrap applies one scale to all strata. The correct
             scale depends on the number of sampled units, and on the
             population size in a small stratum.",
      "i" = "{.val auto} gives a jackknife without this error, and
             {.val {other}} a bootstrap without it."
    ),
    class = "samplyr_warning_bootstrap_scale"
  )
}

#' @noRd
abort_bootstrap_singletons <- function(type, n_lonely, call = caller_env()) {
  abort_samplyr(
    c(
      "{.code type = \"{type}\"} cannot replicate {n_lonely} strat{?um/a} with
       a single sampled unit outside certainty.",
      "x" = "survey's bootstrap resamples the units within each stratum, so it
             cannot estimate the variance of a stratum with one unit.",
      "i" = "{.fn as_svydesign} and {.code type = \"JKn\"} give such a
             stratum a variance under
             {.code options(survey.lonely.psu = \"adjust\")}."
    ),
    class = "samplyr_error_svrep_conversion_failed",
    call = call
  )
}

#' Why survey's multistage rescaled bootstrap cannot replicate an export
#'
#' The two cases `check_mrbbootstrap_supported()` rejects, read from the
#' export's `spec`.
#' @return `NULL` when the export can be replicated, otherwise a list with
#'   the `reason`, `"unequal"` or `"certainty_alone"`, and the stage `entry`.
#' @noRd
mrbbootstrap_refusal <- function(spec, design) {
  # A take-all stage has the fraction 1 everywhere.
  unequal <- Filter(
    function(e) {
      stage_unequal_wor(design$stages[[e$stage]]$draw_spec, e$kind) &&
        !(length(e$prob) > 0L && all(is_certainty_probability(e$prob)))
    },
    spec$stage
  )
  if (length(unequal) > 0L) {
    return(list(reason = "unequal", entry = unequal[[1]]))
  }
  for (k in seq_len(length(spec$stage) - 1L)) {
    entry <- spec$stage[[k]]
    sure <- (entry$certainty %||% rep(FALSE, spec$n_rows)) %in% TRUE
    if (!identical(entry$kind, "wr") && !is_null(entry$prob)) {
      sure <- sure | is_certainty_probability(entry$prob)
    }
    # A zero row is a placeholder from its record's stage on, no selection.
    placeholder <- (spec$zero_from %||% NA) <= entry$stage
    sure <- sure & !(placeholder %in% TRUE)
    if (!any(sure)) {
      next
    }
    upper <- spec
    upper$stage <- spec$stage[seq_len(k)]
    pool <- stage_pool_ids(upper)
    units <- stats::ave(entry$unit$id, pool, FUN = function(u) {
      rep(length(unique(u)), length(u))
    })
    if (any(sure & units == 1L)) {
      return(list(reason = "certainty_alone", entry = entry))
    }
  }
  NULL
}

#' Does the first stage require a separate conversion?
#'
#' These types resample first-stage units within first-stage strata and read
#' no lower stage. survey's conversion does not support two first stages. A
#' PPS stage without replacement has a correction on the probability scale,
#' which JKn and the bootstrap reject ("More distinct fpc values than
#' strata"). Certainty units also form strata that may contain one unit,
#' which the subbootstrap rescales by n / (n - 1) into NaN weights.
#' @noRd
needs_first_stage_rebuild <- function(spec, type) {
  if (!type %in% first_stage_replicate_types) {
    return(FALSE)
  }
  first <- spec$stage[[1]]
  identical(first$kind, "pps_wor") || any(first$certainty %in% TRUE)
}

# The replicate types that resample first-stage units alone. "auto" is
# survey's choice between JK1 and JKn.
first_stage_replicate_types <- c(
  "auto",
  "JK1",
  "JKn",
  "bootstrap",
  "subbootstrap",
  "BRR",
  "Fay"
)

#' Does survey read an unstratified first stage as stratified?
#'
#' A later stage's strata give the first stage a constant strata column, so
#' survey rejects JK1 on it and forms JKn, BRR and Fay replicates from one
#' stratum that contains every unit. These types read only the first stage, so
#' it is converted without that column.
#' @noRd
first_stage_strata_placeholder <- function(svydesign_obj, spec, type) {
  first <- spec$stage[[1]]
  type %in%
    c("auto", "JK1", "JKn", "BRR", "Fay") &&
    isTRUE(svydesign_obj$has.strata) &&
    length(first$strata$user) == 0L &&
    !any(first$certainty %in% TRUE)
}

#' Replicate weights from an unstratified first stage
#'
#' The first stage's units, correction and the final weights are what
#' survey's first-stage replication reads, so JK1 gives the same replicates
#' as on the entire design when no later stage is stratified, and JKn, BRR
#' and Fay stop with an error as for any unstratified first stage.
#' @noRd
svrep_from_unstratified_first_stage <- function(svydesign_obj, type, ...) {
  df <- svydesign_obj$variables
  psu_col <- free_name(names(df), ".rep_psu")
  weight_col <- free_name(c(names(df), psu_col), ".rep_weight")
  fpc_col <- free_name(c(names(df), psu_col, weight_col), ".rep_fpc")
  df[[psu_col]] <- svydesign_obj$cluster[[1]]
  df[[weight_col]] <- 1 / svydesign_obj$prob
  popsize <- svydesign_obj$fpc$popsize
  if (!is_null(popsize)) {
    df[[fpc_col]] <- popsize[, 1]
  }
  first_stage <- survey::svydesign(
    ids = stats::as.formula(paste0("~", psu_col)),
    weights = stats::as.formula(paste0("~", weight_col)),
    fpc = if (!is_null(popsize)) stats::as.formula(paste0("~", fpc_col)),
    data = df
  )
  replicated <- survey_as_svrepdesign(first_stage, type = type, ...)
  replicated$variables[intersect(
    c(psu_col, weight_col, fpc_col),
    names(replicated$variables)
  )] <- NULL
  replicated
}

#' Replicate weights from the first stage alone
#'
#' Certainty units are not random draws. A certainty PSU is a separate stratum,
#' whose selected stage-two units become its sampling units. A certainty unit
#' with no stage below it contributes no variance, so it is left out of the
#' resampling and keeps its full weight in every replicate. The remaining
#' first-stage units are treated as drawn with replacement: the
#' probability-scale correction is dropped, which tends to overstate the
#' variance.
#'
#' survey resamples the stage-two units of a certainty PSU as drawn with
#' replacement. `certainty_lower_correction()` computes the factors that
#' restore stage two's correction where it is exact, and the stages that
#' remain without it are recorded in the attribute
#' `samplyr_certainty_lower_wr`, for the caller to report.
#' @noRd
svrep_from_first_stage <- function(svydesign_obj, spec, type, ...) {
  df <- svydesign_obj$variables
  weight <- 1 / svydesign_obj$prob
  n <- spec$n_rows
  first <- spec$stage[[1]]
  cert <- if (is_null(first$certainty)) {
    rep(FALSE, n)
  } else {
    first$certainty %in% TRUE
  }

  # BRR orders strata by sorting labels, so strata keep the linearized term's
  # labels and certainty strata survey's nested ones.
  stratum <- spec_strata_labels(first, df) %||% rep("1", n)
  psu_id <- group_ids(
    data.frame(stratum = stratum, unit = first$unit$id),
    c("stratum", "unit")
  )
  psu <- as.character(psu_id)
  psu_label <- paste(stratum, first$unit$id, sep = ".")
  lower_entries <- if (length(spec$stages) >= 2L) spec$stage[-1] else list()
  sub <- certainty_substage_split(
    df = df,
    parent_label = psu_label,
    parent_id = psu_id,
    sure = cert,
    lower_entries = lower_entries,
    default_stratum = stratum,
    allow_drawn = FALSE
  )
  if (any(sub$split)) {
    stratum[sub$split] <- sub$stratum_label[sub$split]
    psu[sub$split] <- paste("certainty", sub$unit_id[sub$split], sep = "\r")
  }
  drawn <- !sub$census
  if (!any(drawn)) {
    return(zero_variance_svrep(
      df,
      weight,
      switch(type, auto = "JKn", type),
      replicate_mse(list(...)),
      replicates = list(...)$replicates
    ))
  }
  lower <- certainty_lower_correction(sub, lower_entries, n)
  corrected <- any(lower$factor != 1)
  uncorrected <- if (any(lower$uncorrected)) {
    list(
      stage = lower_entries[[1]]$stage,
      method = lower_entries[[1]]$method,
      below = lower$below
    )
  }

  taken <- names(df)
  psu_col <- free_name(taken, ".rep_psu")
  stratum_col <- free_name(c(taken, psu_col), ".rep_stratum")
  weight_col <- free_name(c(taken, psu_col, stratum_col), ".rep_weight")
  conv <- df[drawn, , drop = FALSE]
  conv[[psu_col]] <- psu[drawn]
  conv[[stratum_col]] <- stratum[drawn]
  conv[[weight_col]] <- weight[drawn]
  first_stage <- survey::svydesign(
    ids = stats::as.formula(paste0("~", psu_col)),
    strata = stats::as.formula(paste0("~", stratum_col)),
    weights = stats::as.formula(paste0("~", weight_col)),
    data = conv,
    nest = TRUE
  )
  replicated <- survey_as_svrepdesign(first_stage, type = type, ...)
  replicated$variables[c(psu_col, stratum_col, weight_col)] <- NULL
  if (all(drawn) && !corrected) {
    attr(replicated, "samplyr_certainty_lower_wr") <- uncorrected
    return(replicated)
  }

  analysis <- stats::weights(replicated, type = "analysis")
  if (corrected) {
    base <- weight[drawn]
    analysis <- base + lower$factor[drawn] * (analysis - base)
  }
  full <- matrix(weight, nrow(df), ncol(analysis))
  full[drawn, ] <- analysis
  spliced <- survey::svrepdesign(
    variables = df,
    repweights = full,
    weights = weight,
    type = switch(replicated$type, subbootstrap = "bootstrap", replicated$type),
    rho = if (identical(replicated$type, "Fay")) replicated$rho,
    # survey sets the scale of BRR and Fay itself, and warns when given one.
    scale = if (!replicated$type %in% c("BRR", "Fay")) replicated$scale,
    rscales = replicated$rscales,
    combined.weights = TRUE,
    mse = replicated$mse
  )
  spliced$type <- replicated$type
  attr(spliced, "samplyr_certainty_lower_wr") <- uncorrected
  spliced
}

#' Stage two's correction inside the PSUs taken with certainty
#'
#' The replicates resample a certainty PSU's stage-two units as drawn with
#' replacement, which omits the factor `1 - f` of their variance, with `f` the
#' stage-two sampling fraction. Where stage two is drawn with equal
#' probabilities without replacement and every stage below it selected all of
#' its units, scaling each replicate weight's deviation from the full-sample
#' weight by `sqrt(1 - f)` restores it, exactly for a total. The decision is
#' taken for each resampling cell (the PSU crossed with stage two's strata),
#' since replicate contrasts are formed across the units of a cell: one factor
#' for every unit of the cell, or none. A cell with a unit inside which a later
#' stage is sampled, whose variance the factor would shrink, a PPS stage two,
#' which has no single factor, and a cell whose fraction is not one value keep
#' the with-replacement reading and are returned as `uncorrected`. A stage two
#' drawn with replacement has no correction to restore, except in a cell of
#' certainty units, which are in strata separate from the random hits. Such a
#' cell is a census. The split already excludes it when every stage below
#' selected all of its units, so a cell that remains is `uncorrected`.
#' @return A list of the row `factor`s (1 where nothing changes), the
#'   `uncorrected` rows, and `below`, TRUE when a later stage sampling inside
#'   them is the reason.
#' @noRd
certainty_lower_correction <- function(sub, lower_entries, n) {
  out <- list(factor = rep(1, n), uncorrected = rep(FALSE, n), below = FALSE)
  split <- sub$split
  if (!any(split)) {
    return(out)
  }
  next_entry <- lower_entries[[1]]
  cell <- as.character(sub$cell_id)
  wr_census <- NULL
  if (identical(next_entry$kind, "wr")) {
    certain <- (next_entry$certainty %||% rep(FALSE, n)) %in% TRUE
    wr_census <- split & as.vector(tapply(certain, cell, all)[cell])
    if (!any(wr_census)) {
      return(out)
    }
  }
  whole_below <- rep(TRUE, n)
  for (e in lower_entries[-1]) {
    certain <- (e$certainty %||% rep(FALSE, n)) %in% TRUE
    whole_below <- whole_below &
      (if (identical(e$kind, "wr")) {
        certain
      } else {
        certain | is_certainty_probability(e$prob %||% rep(0, n))
      })
  }
  whole_below <- as.vector(tapply(whole_below, cell, all)[cell])
  if (!is_null(wr_census)) {
    out$uncorrected <- wr_census & !whole_below
    out$below <- any(out$uncorrected)
    return(out)
  }
  prob <- next_entry$prob %||% rep(NA_real_, n)
  one_fraction <- as.vector(tapply(prob, cell, function(p) {
    all(is.finite(p)) && max(p) - min(p) <= 1e-12 * max(1, abs(p))
  })[cell])
  # Units read in collapsed variance strata are drawn with replacement there.
  pooled <- (next_entry$strata$collapsed %||% rep(FALSE, n)) %in% TRUE
  exact <- split &
    !pooled &
    whole_below &
    one_fraction &
    identical(next_entry$kind, "equal_wor")
  out$factor[exact] <- sqrt(pmax(0, 1 - prob[exact]))
  out$uncorrected <- split & !exact & !pooled
  out$below <- any(out$uncorrected & !whole_below)
  out
}

#' Warn that stage two kept no correction inside a certainty PSU
#'
#' Reads and removes the attribute that `svrep_from_first_stage()` sets.
#' @noRd
warn_certainty_lower_wr <- function(design, type, hint) {
  info <- attr(design, "samplyr_certainty_lower_wr")
  attr(design, "samplyr_certainty_lower_wr") <- NULL
  if (is_null(info)) {
    return(design)
  }
  why <- if (info$below) {
    "A later stage is sampled inside its units, and the correction of stage
     {info$stage} would also reduce the variance of that later stage."
  } else {
    "Stage {info$stage}, drawn with {.val {info$method}}, has no single
     correction that can be applied there."
  }
  warn_samplyr(
    c(
      "{.fn as_svrepdesign} with {.val {type}} treats stage {info$stage}
       inside a PSU selected with certainty as drawn with replacement.",
      "i" = why,
      "i" = "The variance then omits the finite population correction of
             stage {info$stage}, so it tends to be too large when those
             sampling fractions are large.",
      "i" = hint
    ),
    class = "samplyr_warning_replicate_certainty_stage_wr"
  )
  design
}
