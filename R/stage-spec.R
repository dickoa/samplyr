## The per-stage description read by every export route

#' What an executed sample is, stage by stage
#'
#' One entry per executed stage, in execution order. It describes and never
#' stops with an error: each export route checks what it supports and
#' rejects the rest, in its own order, and a preflight can read the same
#' description for a design that some route would reject. It writes no
#' columns, so reading it changes nothing in an export.
#'
#' Per stage:
#' - `kind`: the variance family, from `survey_stage_kind()`.
#' - `unequal`: a variance family the equal-probability estimators do not
#'   cover. That is a PPS without-replacement, balanced, spatial or bounded
#'   stage, regardless of its probabilities, or a with-replacement or Poisson
#'   stage with a measure of size.
#' - `unit`: the unit selected at the stage. `"draw"` for a with-replacement
#'   stage with draw identifiers (its id is the `.draw_k` column), `"cluster"`
#'   (ids in order of first appearance), or `"element"` (the row).
#'   `midstage_element` flags an element stage with stages below it.
#' - `strata`: the user's stratification variables (with the `.zone_k`
#'   column when the stage drew a certainty plan's zones, each zone being a
#'   stratum of the design), the take-all flag when the stage's certainty
#'   units form a separate stratum, and the partition of rows they give
#'   together, numbered in order of first appearance. A stage drawing one
#'   PSU per zone is stratified by its `.variance_stratum_k` variance strata
#'   alone, since a variance stratum may cross the user's strata.
#' - `prob`: the conditional inclusion probability, or for a
#'   with-replacement stage the reciprocal of the stage weight. `census` is
#'   TRUE when every row was selected with certainty.
#' - `pop_count`: the recorded stratum population count, when there is one.
#'
#' @param df The sample's rows as a data frame.
#' @param design,stages The design and the stages it executed.
#' @param phase 1 or 2 for a phase of a two-phase sample, NULL otherwise.
#' @noRd
export_stage_spec <- function(df, design, stages, phase = NULL) {
  n_stages <- length(stages)
  entries <- lapply(seq_len(n_stages), function(pos) {
    stage_idx <- stages[pos]
    stage_spec <- design$stages[[stage_idx]]
    draw_spec <- stage_spec$draw_spec
    kind <- survey_stage_kind(draw_spec)
    strata <- spec_stage_strata(df, design, stage_idx, kind)
    list(
      stage = stage_idx,
      name = stage_token(design, stage_idx),
      method = draw_spec$method,
      kind = kind,
      unequal = stage_is_unequal(draw_spec, kind),
      systematic = if (is_systematic_draw(draw_spec)) {
        draw_spec$method
      } else {
        NA_character_
      },
      unit = spec_unit_within_strata(
        spec_stage_unit(df, stage_spec, stage_idx),
        strata$id
      ),
      midstage_element = is_null(stage_spec$clusters) &&
        !spec_has_draw_ids(df, stage_spec, stage_idx) &&
        pos < n_stages,
      strata = strata,
      certainty = df[[stage_column("certainty", stage_idx)]],
      prob = spec_stage_prob(df, stage_idx),
      # Expected hits of 1 are no census.
      census = !identical(kind, "wr") && spec_stage_census(df, stage_idx),
      pop_count = df[[stage_column("fpc", stage_idx)]]
    )
  })
  names(entries) <- as.character(stages)
  structure(
    list(
      phase = phase,
      stages = stages,
      n_rows = nrow(df),
      stage = entries,
      zero_from = attr(df, "zero_from")
    ),
    class = "samplyr_export_spec"
  )
}

#' A variance family the equal-probability estimators do not cover
#'
#' Read from the design alone, so the export and [variance_estimators()]
#' classify a stage the same way.
#' @noRd
stage_is_unequal <- function(draw_spec, kind = survey_stage_kind(draw_spec)) {
  kind %in%
    c("pps_wor", "unsupported") ||
    (kind %in% c("wr", "rs_poisson") && !is_null(draw_spec$mos))
}

#' A first stage the generic replicate types read as drawn with replacement
#'
#' They resample first-stage units, so a PPS first stage drawn without
#' replacement loses its finite population correction, and the
#' minimum-replacement methods are read as with replacement. Unequal
#' probabilities at later stages, and a first stage drawn with replacement,
#' reach the variance through the weights. A stage drawing one PSU per zone
#' has the with-replacement variance within its groups, so it loses nothing.
#' @noRd
stage_replicated_as_wr <- function(
  draw_spec,
  kind = survey_stage_kind(draw_spec)
) {
  (identical(kind, "pps_wor") && !draws_one_per_zone(draw_spec)) ||
    is_dependent_hit_draw(draw_spec)
}

#' @noRd
spec_has_draw_ids <- function(df, stage_spec, stage_idx) {
  is_multi_hit_method(stage_spec$draw_spec) &&
    stage_column("draw", stage_idx) %in% names(df)
}

#' @noRd
spec_stage_unit <- function(df, stage_spec, stage_idx) {
  if (spec_has_draw_ids(df, stage_spec, stage_idx)) {
    col <- stage_column("draw", stage_idx)
    return(list(kind = "draw", source = col, id = df[[col]]))
  }
  if (!is_null(stage_spec$clusters)) {
    # Ids in order of first appearance, even for one column.
    vars <- stage_spec$clusters$vars
    return(list(kind = "cluster", source = vars, id = group_ids(df, vars)))
  }
  list(kind = "element", source = character(0), id = seq_len(nrow(df)))
}

#' A draw identifier restarts in each stratum, so a hit is identified
#' within its stratum.
#' @noRd
spec_unit_within_strata <- function(unit, strata_id) {
  if (!identical(unit$kind, "draw") || is_null(strata_id)) {
    return(unit)
  }
  unit$id <- group_ids(
    data.frame(stratum = strata_id, draw = unit$id),
    c("stratum", "draw")
  )
  unit
}

#' Certainty units are a take-all stratum of the stage when its variance
#' family is PPS without or with replacement and it has any
#' @noRd
spec_stage_strata <- function(df, design, stage_idx, kind) {
  variance <- stage_variance_strata(df, design, stage_idx)
  user <- variance$vars
  cert_col <- stage_column("certainty", stage_idx)
  # Certainty units are a take-all stratum at every stage, also inside a
  # stage drawn with replacement, which takes them once.
  certainty <- if (
    kind %in%
      c("pps_wor", "wr") &&
      cert_col %in% names(df) &&
      any(df[[cert_col]])
  ) {
    df[[cert_col]]
  }
  declared_certain <- identical(variance$source, "declared") &&
    any(variance$certain)
  # Declared variance strata never pool a unit of probability one.
  if (declared_certain) {
    certainty <- variance$certain
  }
  id <- if (length(user) > 0L || !is_null(certainty)) {
    parts <- df[user]
    if (declared_certain) {
      # Certain units keep their design stratum, regardless of their label.
      for (v in user) {
        parts[[v]][certainty] <- NA
      }
      for (v in variance$design) {
        key <- free_name(names(parts), paste0(".design_", v))
        parts[[key]] <- df[[v]]
        parts[[key]][!certainty] <- NA
      }
    }
    if (!is_null(certainty)) {
      parts[[free_name(names(parts), ".certainty")]] <- certainty
    }
    group_ids(parts, names(parts))
  }
  list(
    user = user,
    certainty = certainty,
    id = id,
    design = variance$design,
    collapsed = variance$collapsed,
    source = variance$source
  )
}

#' @noRd
spec_stage_prob <- function(df, stage_idx) {
  weight <- df[[stage_column("weight", stage_idx)]]
  if (is_null(weight)) NULL else 1 / weight
}

#' @noRd
spec_stage_census <- function(df, stage_idx) {
  prob <- spec_stage_prob(df, stage_idx)
  !is_null(prob) && all(is_certainty_probability(prob))
}

#' @noRd
abort_survey_midstage_element <- function(stage_idx, call = caller_env()) {
  abort_problem(midstage_element_problem(stage_idx), call = call)
}

#' An element-sampling stage with stages below it, which survey cannot nest
#' @noRd
midstage_element_problem <- function(stage_idx) {
  problem(
    "samplyr_error_survey_midstage_element",
    c(
      "Cannot export stage {stage_idx} to {.fn survey::svydesign}:
       an unclustered element-sampling stage followed by later
       stages cannot be expressed as nested cluster sampling.",
      "i" = "If stage {stage_idx} selects whole clusters, declare
             them with {.fn cluster_by}.",
      "i" = "If it selects elements, this is phase sampling:
             execute stages 1-{stage_idx} as phase 1, then run the
             remaining stages as a {.emph separate design} on that
             result (not a continuation of this one).
             {.fn as_svydesign} then exports via
             {.fn survey::twophase}.",
      "i" = "Each phase declares its own units with {.fn cluster_by};
             they need not be the same. Export links the phases on the
             phase-1 identifier, so keep it on the phase-2 frames."
    ),
    note = paste0(
      "Stage ",
      stage_idx,
      " selects elements and has stages below it"
    ),
    stage = stage_idx
  )
}

#' Read the stage-1 units selected with probability 1 as certainty units
#'
#' A take-all stratum, or a unit whose probability reaches 1 with no
#' certainty rule, is not a random draw. With a stage below, a correction of
#' one would remove that stage's variance from the replicates, so the
#' replicate conversion uses its next-stage units as the sampling units, as
#' for a certainty unit. A single stage keeps its correction, which gives such a
#' unit no variance and is exact. A first stage drawn with replacement has
#' no such units.
#' @noRd
flag_probability_one <- function(spec) {
  first <- spec$stage[[1]]
  if (
    length(spec$stages) < 2L ||
      identical(first$kind, "wr") ||
      is_null(first$prob)
  ) {
    return(spec)
  }
  sure <- is_certainty_probability(first$prob)
  if (any(sure)) {
    flagged <- first$certainty %||% rep(FALSE, length(sure))
    spec$stage[[1]]$certainty <- flagged %in% TRUE | sure
  }
  spec
}

#' Ids of the last kept stage's selection pools across parent stages
#' @noRd
stage_pool_ids <- function(spec) {
  k <- length(spec$stage)
  prior <- if (k > 1L) {
    unlist(
      lapply(spec$stage[seq_len(k - 1L)], function(e) {
        list(e$strata$id %||% rep(1L, spec$n_rows), e$unit$id)
      }),
      recursive = FALSE
    )
  } else {
    list()
  }
  path <- c(prior, list(spec$stage[[k]]$strata$id %||% rep(1L, spec$n_rows)))
  names(path) <- paste0("v", seq_along(path))
  as.integer(vctrs::vec_group_id(vctrs::new_data_frame(path)))
}

#' Ids of the last kept stage's units, unique across their parents
#'
#' Cluster ids may repeat across strata and parents, so a unit is named by
#' its strata and units at every kept stage.
#' @noRd
stage_path_ids <- function(spec) {
  path <- unlist(
    lapply(spec$stage, function(e) {
      list(e$strata$id %||% rep(1L, spec$n_rows), e$unit$id)
    }),
    recursive = FALSE
  )
  names(path) <- paste0("v", seq_along(path))
  as.integer(vctrs::vec_group_id(vctrs::new_data_frame(path)))
}
