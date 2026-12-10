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

#' What to tell someone whose shared weights came from a two-phase sample
#'
#' Neither export route takes it, so neither may name the other. The one
#' thing that does work is sharing from the first phase, whose own export is
#' single-phase.
#' @noRd
shared_twophase_source_advice <- function() {
  c(
    "x" = "The sample its weights were shared from is two-phase.",
    "i" = "A shared weight linearizes as the contributions of the source
           units it came from, and those rows carry one selection's strata
           and units, which a two-phase sample does not have.",
    "i" = "Share weights from the first-phase sample instead, or from the
           master if the second phase is an occasion activation, or
           replicate with {.code type = \"gen_boot\"} or
           {.code \"fay_gen_rep\"}."
  )
}

#' Unequal-probability methods drawn without replacement at phase 1
#'
#' [survey::twophase()] takes no `pps` specification for its first phase, so
#' these have no linearization route through it. `kinds` widens the question to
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
  # An unknown family is refused, never inferred over.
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

#' Does every phase-2 row carry the position of its phase-1 row?
#'
#' A phase drawn from the phase-1 sample alone keeps each phase-1 row's
#' position, which links the phases exactly. Rows a later stage drew from
#' a register of its own carry none, and link through the identifiers the
#' phases declare.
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
        "Two-phase conversion needs a variable linking the phases.",
        "i" = "Neither phase declares a unit identifier that both samples
               carry.",
        "i" = "Declare the sampling units with {.fn cluster_by}, and keep the
               phase-1 identifier on the phase-2 frames."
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
          "{.field {var}} cannot link the phases.",
          "x" = "Phase 1 holds {.cls {vctrs::vec_ptype_full(df1[[var]])}} and
                 phase 2 holds {.cls {vctrs::vec_ptype_full(df2[[var]])}}.",
          "i" = "Give the identifier the same type in both phases."
        ),
        class = "samplyr_error_twophase_bridge",
        call = call
      )
    }
  }

  keys1 <- df1[, bridge_vars, drop = FALSE]
  keys2 <- df2[, bridge_vars, drop = FALSE]

  # Missing phase keys never link.
  incomplete2 <- !stats::complete.cases(keys2)
  if (any(incomplete2)) {
    abort_samplyr(
      c(
        "{sum(incomplete2)} phase-2 row{?s} {?has/have} a missing
         {.field {bridge_vars}}.",
        "x" = "A row with no identifier cannot be matched to the phase-1
               sample.",
        "i" = "Missing values never link two phases."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }
  keys1 <- keys1[stats::complete.cases(keys1), , drop = FALSE]

  # Only reachable phase-1 keys must be unique.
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
        "{nrow(orphans)} phase-2 {.field {bridge_vars}} value{?s} {?is/are}
         absent from the phase-1 sample.",
        "x" = "{format_pool_sample(format_key_preview(orphans))}",
        "i" = "Every phase-2 observation must belong to a phase-1 unit."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }

  if (any(matches$count > 1)) {
    ambiguous <- matches$key[matches$count > 1, , drop = FALSE]
    abort_samplyr(
      c(
        "{.field {bridge_vars}} does not identify phase-1 rows uniquely.",
        "x" = "{format_pool_sample(format_key_preview(ambiguous))} match more than one
               phase-1 row, so the join would be many-to-many and would
               duplicate observations.",
        "i" = "A finer identifier shared by both phases resolves this."
      ),
      class = "samplyr_error_twophase_bridge",
      call = call
    )
  }

  bridge_vars
}

#' The units of an export's last kept stage that are no random draw
#'
#' A recorded certainty unit, or a unit drawn without replacement with
#' probability 1. A stage drawn with replacement records expected hits, which
#' can reach 1 in a random draw, so only its recorded certainty units count.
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
#' `survey::twophase()` builds phase 1 without `nest`, so it refuses one
#' primary unit whatever its strata. When phase 1 could only have selected
#' what it did, phase 2 is a sample of that unit's population itself. A
#' final weight of one does not show it, since stage weights can cancel and
#' a unit drawn with replacement can be hit more than once. So every stage
#' must have taken each of its units for sure, by its own mechanism (only a
#' recorded certainty counts at a stage drawn with replacement). A
#' fixed-size stage whose units are all sure gave the others no chance, and
#' a stage drawn with replacement whose hits are all recorded certainties
#' had no draw left. A random-size stage can miss units by chance, and a
#' pool in which it selected nothing leaves no row. It has to be proved to
#' take every unit of every pool. Execution records every such empty pool,
#' so where the record names none at the stage, its pools are those with
#' rows, and each must hold as many units, all sure, as its population
#' count. A sample without the record leaves its empty pools unknown, and
#' only the design can prove the stage, see `bernoulli_takes_every_unit()`.
#' A fixed-size stage without a
#' variance formula of its own takes at least one unit in every pool it
#' draws from, so its pools must hold as many units as their recorded
#' population counts. The proof reads the sample and the design alone, so it
#' is the same with or without a frame digest, and a sample changed after
#' execution never qualifies. It reads every unit selected, including those
#' an empty stage below left with no row, from their execution records.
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
#' Every phase-1 quantity the export reads (each stage's weight, fpc, certainty,
#' zone, pair and hit number, and the ids and strata) is constant within a
#' final-stage pool, so phase 2's rows take them from their pool and no row
#' identifier is needed. Below a stage that can repeat a unit the pool is one
#' hit, which phase 2 names by its carried hit number. The final stage's weight
#' absorbs phase 2's, so its take, probability and weight agree. `NULL` when the
#' shape does not apply.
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
        ".variance_group_",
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

#' Rows of the stage-1 units taken whole
#'
#' A recorded certainty unit, or a unit of a stage drawn without replacement
#' whose probability is 1, as a census stratum gives. A with-replacement
#' stage's expected hits never count. Neither does the weight of a stage
#' that does not give its own probability (`flag_only_stage`). A reserve
#' settlement rewrites that stage's weights, and an occasion's panels rotate
#' the units of the stage they are assigned at, so a unit of a census is in
#' some occasions only. There the recorded flag alone counts. Rows added for
#' a reserve carry their parent's certainty in the same two columns.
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
