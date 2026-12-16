#' @noRd
survey_phase_info <- function(sample) {
  prev_phase <- get_prev_phase(sample)
  has_prev_sample <- is.list(prev_phase) && is_tbl_sample(prev_phase$sample)
  has_three_phase <- has_prev_sample &&
    !is_null(sample_prev_phase(prev_phase$sample))
  is_twophase <- has_prev_sample && !has_three_phase

  list(
    prev_phase = prev_phase,
    has_prev_sample = has_prev_sample,
    has_three_phase = has_three_phase,
    is_twophase = is_twophase
  )
}

#' The error message for shared weights whose source sample is two-phase
#'
#' `type` is the replicate type, or `NULL` for the linearized export. The
#' generalized replicate types accept this source and do not call this helper.
#' @noRd
shared_twophase_source_message <- function(type = NULL) {
  result <- "the result of {.fn share_weights} when the source sample is a
             two-phase sample"
  if (is_null(type)) {
    return(c(
      paste0("{.fn as_svydesign} cannot export ", result, "."),
      "i" = "A shared weight is exported as the contributions of the source
             units, with the strata and sampling units of one selection, and
             a two-phase sample has two selections.",
      "i" = "Share weights from the phase-1 sample instead, or use
             {.fn as_svrepdesign} with {.code type = \"gen_boot\"} or
             {.code \"fay_gen_rep\"}."
    ))
  }
  with_type <- if (identical(type, "auto")) {
    "the default replicate type"
  } else {
    paste0("{.code type = \"", type, "\"}")
  }
  c(
    paste0(
      "{.fn as_svrepdesign} with ",
      with_type,
      " cannot export ",
      result,
      "."
    ),
    "i" = "Use {.code type = \"gen_boot\"} or {.code \"fay_gen_rep\"}, which
           accept a two-phase source sample, or share weights from the phase-1
           sample."
  )
}

#' Unequal-probability methods drawn without replacement at phase 1
#'
#' [survey::twophase()] accepts no `pps` specification for its first phase,
#' so these cannot be linearized through it. `kinds` widens the question to
#' other variance families, such as `"unsupported"` for the spatial and bounded
#' methods, which have none at any phase. Read from the phase-1 design before
#' anything else about the export, so that a linkage problem downstream of it is
#' not reported in its place.
#' @noRd
phase1_pps_methods <- function(prev_phase, kinds = "pps_wor") {
  if (is_null(prev_phase)) {
    return(character(0))
  }
  design1 <- prev_phase$design %||% get_design(prev_phase$sample)
  stages1 <- prev_phase$stages %||% get_stages_executed(prev_phase$sample)
  pps <- vapply(
    stages1,
    function(i) {
      survey_stage_kind(design1$stages[[i]]$draw_spec) %in% kinds
    },
    logical(1)
  )
  unique(vapply(
    stages1[pps],
    function(i) {
      design1$stages[[i]]$draw_spec$method
    },
    character(1)
  ))
}

#' The variance kind of each executed stage
#' @noRd
stage_kinds <- function(design, stages) {
  vapply(
    stages,
    function(i) survey_stage_kind(design$stages[[i]]$draw_spec),
    character(1)
  )
}

#' Classify a stage's selection method for variance export.
#'
#' Centralizes the `wr`, `rs_poisson`, `pps_wor`, `equal_wor`, and
#' `unsupported` families used by FPC, PPS, and replicate decisions.
#' @noRd
survey_stage_kind <- function(draw_spec) {
  # The export's last kept stage, read as drawn with replacement.
  if (isTRUE(draw_spec$export_wr)) {
    return("wr")
  }
  # Controlled and spatially balanced methods lack a supported linearization,
  # and so does a registered draw both balanced and spread.
  if (
    !is_null(draw_spec$bounds) ||
      draw_spec$method %in% spatial_balanced_methods ||
      (!is_null(draw_spec$aux) && !is_null(draw_spec$spread))
  ) {
    return("unsupported")
  }

  # A registered variance family overrides inference from method metadata.
  # An unknown family stops with an error and is never inferred.
  if (!is_null(draw_spec$method_variance)) {
    check_variance_family(draw_spec$method_variance, draw_spec$method)
    return(switch(
      draw_spec$method_variance,
      srs = "equal_wor",
      pps_brewer = "pps_wor",
      poisson = "rs_poisson",
      wr = "wr",
      unsupported = "unsupported",
      # Approximated as built-ins of its class. A registered WOR method has a
      # size measure, and Brewer's approximation is SRS at equal probabilities.
      systematic = "pps_wor",
      balanced = "pps_wor",
      spatial = "unsupported",
      pmr = "wr"
    ))
  }
  method <- draw_spec$method
  if (
    method %in%
      multi_hit_methods ||
      identical(draw_spec$method_type, "wr")
  ) {
    return("wr")
  }
  if (method %in% rs_poisson_methods) {
    return("rs_poisson")
  }
  if (identical(draw_spec$method_type, "wor")) {
    # Route custom WOR by fixed or random sample size.
    if (identical(draw_spec$method_fixed, FALSE)) {
      return("rs_poisson")
    }
    return("pps_wor")
  }
  if (is_balanced_type(draw_spec$method_type)) {
    # Route custom balanced methods with cube rather than SRS variance.
    return("pps_wor")
  }
  if (method %in% pps_wor_methods || method %in% balanced_methods) {
    return("pps_wor")
  }
  "equal_wor"
}

#' Does every phase-2 row record the position of its phase-1 row?
#'
#' A phase drawn from the phase-1 sample alone keeps the position of each
#' phase-1 row, which links the phases exactly. For rows of a later stage
#' drawn from a separate register, no position is recorded, and they are
#' linked through the identifiers declared in the phases.
#' @noRd
phase_rows_linked <- function(df2, row_col, n1) {
  rows <- df2[[row_col]]
  !is_null(rows) &&
    length(rows) > 0L &&
    !anyNA(rows) &&
    all(rows >= 1L & rows <= n1)
}

#' Resolve the variables that match phase-2 rows into the phase-1 data
#'
#' Uses identifiers shared by both phases and requires a unique phase-1 match.
#' Phase-2 descendants may repeat that bridge.
#' @noRd
resolve_phase_bridge <- function(
  phase1_ids,
  phase2_ids,
  df1,
  df2,
  call = caller_env()
) {
  candidates <- unique(c(phase1_ids, phase2_ids))
  bridge_vars <- candidates[
    candidates %in% names(df1) & candidates %in% names(df2)
  ]

  if (length(bridge_vars) == 0) {
    abort_samplyr(
      c(
        "The export of a two-phase sample requires a unit identifier that
         is a column of both phases.",
        "x" = "No unit identifier declared in either phase is a column of
               both samples.",
        "i" = "Declare the sampling units with {.fn cluster_by}, and include
               the phase-1 identifier in the phase-2 frame."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }

  for (var in bridge_vars) {
    compatible <- tryCatch(
      {
        vctrs::vec_ptype2(df1[[var]], df2[[var]])
        TRUE
      },
      error = function(e) FALSE
    )
    if (!compatible) {
      abort_samplyr(
        c(
          "{.field {var}} must have compatible types in both phases.",
          "x" = "{.field {var}} is
                 {.cls {vctrs::vec_ptype_full(df1[[var]])}} in phase 1 and
                 {.cls {vctrs::vec_ptype_full(df2[[var]])}} in phase 2."
        ),
        class = "samplyr_error_twophase_bridge",
        call = call
      )
    }
  }

  keys1 <- df1[, bridge_vars, drop = FALSE]
  keys2 <- df2[, bridge_vars, drop = FALSE]
  key_noun <- if (length(bridge_vars) == 1L) "value" else "combination"
  key_unit <- if (length(bridge_vars) == 1L) {
    "value"
  } else {
    "combination of values"
  }

  # Missing phase keys never link.
  incomplete2 <- !stats::complete.cases(keys2)
  if (any(incomplete2)) {
    abort_samplyr(
      c(
        "Each phase-2 row must have a value of {.field {bridge_vars}}.",
        "x" = "{sum(incomplete2)} phase-2 row{?s} {?has/have} a missing
               value.",
        "i" = "The phase-2 rows are matched to the phase-1 sample on
               {cli::qty(length(bridge_vars))}{?this column/these columns},
               and a missing value matches no row."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }
  keys1 <- keys1[stats::complete.cases(keys1), , drop = FALSE]

  # Only the phase-1 keys matched by phase 2 must be unique.
  distinct2 <- unique(keys2)
  matches <- vctrs::vec_count(
    vctrs::vec_slice(
      keys1,
      !is.na(vctrs::vec_match(keys1, distinct2))
    ),
    sort = "none"
  )

  reachable <- distinct2[
    !is.na(vctrs::vec_match(distinct2, matches$key)),
    ,
    drop = FALSE
  ]
  if (nrow(reachable) < nrow(distinct2)) {
    orphans <- distinct2[
      is.na(vctrs::vec_match(distinct2, matches$key)),
      ,
      drop = FALSE
    ]
    abort_samplyr(
      c(
        "Each {key_unit} of {.field {bridge_vars}} in phase 2 must be
         present in the phase-1 sample.",
        "x" = "{nrow(orphans)} phase-2 {key_noun}{?s} {?is/are} absent from
               the phase-1 sample.",
        "x" = "{format_pool_sample(format_key_preview(orphans))}"
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }

  if (any(matches$count > 1)) {
    ambiguous <- matches$key[matches$count > 1, , drop = FALSE]
    abort_samplyr(
      c(
        "Each {key_unit} of {.field {bridge_vars}} in phase 2 must match
         exactly one phase-1 row.",
        "x" = "{format_pool_sample(format_key_preview(ambiguous))}
               {cli::qty(nrow(ambiguous))}{?matches/match} more than one
               phase-1 row, and the match would duplicate phase-2
               rows.",
        "i" = "Declare with {.fn cluster_by} a unit identifier that
               distinguishes these rows and is a column of both phases."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }

  bridge_vars
}

#' The units of the last exported stage that are not randomly selected
#'
#' A recorded certainty unit, or a unit drawn without replacement with
#' probability 1. A stage drawn with replacement records expected hits, which
#' can equal 1 for a random draw, so only its recorded certainty units count.
#' @param draw_spec The stage as drawn, before `with_replacement_stage()`.
#' @noRd
export_stage_sure <- function(entry, draw_spec, n) {
  certain <- (entry$certainty %||% rep(FALSE, n)) %in% TRUE
  if (identical(survey_stage_kind(draw_spec), "wr")) {
    return(certain)
  }
  certain | is_certainty_probability(entry$prob %||% rep(0, n))
}

#' Read a stage of the export as drawn with replacement
#' @noRd
with_replacement_stage <- function(design, stage) {
  design$stages[[stage]]$draw_spec$export_wr <- TRUE
  design
}

#' A stage drawn with unequal probabilities without replacement
#'
#' A PPS, balanced or spatial stage given a size. Its units have no common
#' sampling fraction in a stratum. One draw per zone has the
#' with-replacement variance and none.
#' @noRd
stage_unequal_wor <- function(draw_spec, kind = survey_stage_kind(draw_spec)) {
  kind %in%
    c("pps_wor", "unsupported") &&
    !is_null(draw_spec$mos) &&
    !draws_one_per_zone(draw_spec)
}

#' @noRd
survey_is_activation <- function(phase_info) {
  identical(phase_info$prev_phase$transition, "panel_activation")
}

#' Is phase 1 fixed, in a single primary unit?
#'
#' `survey::twophase()` builds phase 1 without `nest`, so it stops with an
#' error on a single primary unit, regardless of its strata. When phase 1
#' could only have selected the units it selected, phase 2 is a sample of
#' the population of that unit. A final weight of one does not show it,
#' because stage weights can cancel and a unit drawn with replacement can be
#' hit more than once. So every stage must have selected each of its units
#' with certainty, by its own method (only a recorded certainty counts at a
#' stage drawn with replacement). A fixed-size stage whose units are all
#' certainty units gave the other units inclusion probability 0, and a stage
#' drawn with replacement whose hits are all recorded certainties has no
#' random draw. A random-size stage can select no unit in a pool, and that
#' pool then has no row. It must be shown to select every unit of every
#' pool. `execute()` records every such empty pool, so where the record has
#' none at the stage, its pools are those with rows, and each must contain
#' as many units, all certainty units, as its population count. For a sample
#' without the record, the empty pools are unknown, and only the design can
#' show the property, see `bernoulli_takes_every_unit()`. A fixed-size stage
#' without a separate variance formula selects at least one unit in every
#' pool, so its pools must contain as many units as their recorded
#' population counts. This function reads the sample and the design alone, so it
#' is the same with or without a frame digest, and a sample changed after
#' execution never qualifies. It reads every selected unit from its
#' execution record, including units with no row because a lower stage is
#' empty.
#' @noRd
phase1_is_fixed_one_unit <- function(phase1) {
  if (
    !is_tbl_sample(phase1) ||
      !is_null(sample_prev_phase(phase1))
  ) {
    return(FALSE)
  }
  design1 <- get_design(phase1)
  stages1 <- get_stages_executed(phase1)
  if (
    nrow(phase1) == 0L ||
      !identical(as.integer(stages1), seq_along(design1$stages)) ||
      !sample_realization_status(phase1)$ok
  ) {
    return(FALSE)
  }
  df1 <- sample_every_unit_rows(phase1, design1, stages1)
  if (is_null(df1)) {
    return(FALSE)
  }
  spec1 <- export_stage_spec(df1, design1, stages1)
  for (pos in seq_along(stages1)) {
    k <- stages1[pos]
    entry <- list(
      prob = spec_stage_prob(df1, k),
      certainty = df1[[stage_column("certainty", k)]]
    )
    draw <- design1$stages[[k]]$draw_spec
    if (!all(export_stage_sure(entry, draw, nrow(df1)))) {
      return(FALSE)
    }
    if (is_random_size_method(draw)) {
      recorded <- identical(stage_pool_evidence(phase1, k), "none_empty") &&
        stage_takes_every_unit(df1, spec1, pos, k)
      if (
        !recorded &&
          !bernoulli_takes_every_unit(design1$stages[[k]], df1, pos, k)
      ) {
        return(FALSE)
      }
    } else if (
      !survey_stage_kind(draw) %in% c("equal_wor", "pps_wor", "wr") &&
        !stage_takes_every_unit(df1, spec1, pos, k)
    ) {
      return(FALSE)
    }
  }
  # survey sees the sample's rows, so its primary units are counted there.
  rows1 <- as.data.frame(phase1)
  first <- design1$stages[[stages1[1]]]
  if (is_null(first$clusters)) {
    return(nrow(rows1) == 1L)
  }
  nrow(unique(rows1[c(first$strata$vars, first$clusters$vars)])) == 1L
}

#' A subsample within phase 1's final-stage pools, as phase 1's sample
#'
#' Every phase-1 quantity read by the export (the weight, fpc, certainty,
#' zone, pair and hit number of each stage, and the ids and strata) is
#' constant within a final-stage pool, so the phase-2 rows copy them from
#' their pool and no row identifier is needed. Below a stage that can select
#' a unit more than once, the pool is one hit, identified in phase 2 by the
#' recorded hit number. The weight of the final stage includes the phase-2
#' weight, so its sample size, probability and weight agree. `NULL` when the
#' structure does not apply.
#' @noRd
compose_within_pool_subsample <- function(x) {
  phase1 <- get_prev_phase(x)$sample
  design2 <- get_design(x)
  stages2 <- get_stages_executed(x)
  pool_vars <- within_pool_subsample_vars(design2, stages2, phase1)
  if (is_null(pool_vars)) {
    return(NULL)
  }
  design1 <- get_design(phase1)
  stages1 <- get_stages_executed(phase1)
  df1 <- with_phase_draw_columns(as.data.frame(phase1), phase1)
  df2 <- as.data.frame(x)

  # A hit number is constant within its pool, which it names.
  stage_cols <- intersect(
    paste0(
      c(
        ".weight_",
        ".fpc_",
        ".certainty_",
        ".zone_",
        ".variance_stratum_",
        ".draw_"
      ),
      rep(stages1, each = 6L)
    ),
    names(df1)
  )
  lookup <- vctrs::vec_unique(df1[c(pool_vars, stage_cols)])
  if (vctrs::vec_duplicate_any(lookup[pool_vars])) {
    return(NULL)
  }
  row <- if (length(pool_vars) == 0L) {
    rep(1L, nrow(df2))
  } else {
    vctrs::vec_match(df2[pool_vars], lookup[pool_vars])
  }
  if (anyNA(row)) {
    return(NULL)
  }

  weight <- df2$.weight
  factor2 <- df2[[stage_column("weight", stages2)]]
  df2 <- df2[setdiff(names(df2), samplyr_reserved_names(names(df2)))]
  for (col in stage_cols) {
    df2[[col]] <- lookup[[col]][row]
  }
  last <- stage_column("weight", max(stages1))
  df2[[last]] <- df2[[last]] * factor2
  df2$.weight <- weight
  df2$.sample_id <- seq_len(nrow(df2))
  df2$.stage <- max(stages1)

  product <- Reduce(`*`, df2[stage_column("weight", stages1)])
  if (!isTRUE(all.equal(product, weight))) {
    abort_internal(
      "Internal error: the composed stage weights do not multiply to
       {.field .weight}."
    )
  }
  new_tbl_sample(
    df2,
    composed_design(
      design1,
      design2,
      census = spec_stage_census(as.data.frame(x), stages2),
      census1 = spec_stage_census(as.data.frame(phase1), max(stages1))
    ),
    stages1,
    seed = attr(phase1, "seed"),
    metadata = c(
      attr(phase1, "metadata"),
      list(composed_certain_wr = composed_certain_wr(phase1))
    )
  )
}

#' Rows of the stage-1 units selected with certainty
#'
#' A recorded certainty unit, or a unit of a stage drawn without replacement
#' whose probability is 1, as in a take-all stratum. The expected hits of a
#' stage drawn with replacement never count. Neither does the weight of a
#' stage whose weight is not the inverse of its probability
#' (`flag_only_stage`). Finalizing with reserve units rewrites the weights of
#' that stage, and the panels of an occasion rotate the units of the stage
#' where they are assigned, so a unit of a census is in some occasions only.
#' There the recorded flag alone counts. Rows added for a reserve have the
#' certainty of their parent in the same two columns.
#' @noRd
stage1_sure_rows <- function(df, design, stages, flag_only_stage = NULL) {
  first <- stages[1]
  flag <- df[[stage_column("certainty", first)]]
  if (
    !is_null(flag_only_stage) &&
      as.integer(first) %in% as.integer(flag_only_stage)
  ) {
    return((flag %||% rep(FALSE, nrow(df))) %in% TRUE)
  }
  entry <- list(prob = spec_stage_prob(df, first), certainty = flag)
  export_stage_sure(entry, design$stages[[first]]$draw_spec, nrow(df)) %in%
    TRUE
}
