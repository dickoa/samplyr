#' Collect cluster variables from all stages before the given stage
#' @noRd
collect_ancestor_cluster_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    if (!is_null(spec$clusters)) vars <- c(vars, spec$clusters$vars)
  }
  unique(vars)
}

#' Stratum variables of the stages above, fixed within each of their units
#'
#' A later stage that stratifies by one of them again uses it to pick each
#' parent's row of a table of sample sizes, not as a category the parent
#' must have.
#' @noRd
collect_ancestor_strata_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    if (!is_null(spec$strata)) vars <- c(vars, spec$strata$vars)
  }
  unique(vars)
}

#' Identity of the realized ancestor occurrence containing each unit of a stage
#'
#' Adds pool-qualified draw indices for with-replacement ancestors.
#' @noRd
collect_ancestor_occurrence_vars <- function(
  design,
  stage_idx,
  sample,
  call = caller_env()
) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    draw_col <- stage_column("draw", i)
    if (is_multi_hit_method(spec$draw_spec)) {
      if (!draw_col %in% names(sample)) {
        abort_panel_missing_identity(
          i,
          draw_col,
          occurrence = TRUE,
          call = call
        )
      }
      vars <- c(vars, spec$strata$vars, spec$clusters$vars, draw_col)
    } else if (!is_null(spec$clusters)) {
      vars <- c(vars, spec$clusters$vars)
    }
  }
  unique(vars)
}

#' Each earlier stage's cluster variables, in stage order
#' @noRd
ancestor_cluster_levels <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(list())
  }
  levels <- lapply(design$stages[seq_len(stage_idx - 1L)], function(s) {
    s$clusters$vars
  })
  Filter(length, levels)
}

#' The stratification variables a pool's label shows
#'
#' Omits the variables that repeat the parent's own identifier.
#' @noRd
strata_label_vars <- function(strata_spec) {
  strata_spec$label_vars %||% strata_spec$vars
}

#' Stop with an error when the units of an assignment cannot be distinguished
#'
#' A missing draw index would silently coarsen the identity.
#' @noRd
abort_panel_missing_identity <- function(
  stage_num,
  columns,
  occurrence,
  call = caller_env()
) {
  abort_samplyr(
    c(
      "Panel assignment requires {cli::qty(length(columns))}{?a column/columns}
       absent from the sample.",
      "x" = if (occurrence) {
        "Stage {stage_num} is drawn with replacement, so its units are hits,
         and {.field {columns}} is missing."
      } else {
        "The assignment units and pools of stage {stage_num} are built from
         {.field {columns}}."
      },
      "i" = if (occurrence) {
        "Without the draw index, two hits of one cluster are treated as one
         unit and are assigned one panel."
      },
      "i" = "Design columns are removed by modifying a sample after it was
             executed. Assign panels on the sample {.fn execute} returned."
    ),
    class = "samplyr_error_panel_missing_identity",
    call = call
  )
}

#' @noRd
extract_control_vars <- function(control_quos) {
  if (is_null(control_quos) || length(control_quos) == 0) {
    return(character(0))
  }

  # all.vars() omits the functions called, such as desc() and serp(),
  # so a column named like one of them is still read.
  vars <- unique(unlist(lapply(control_quos, function(q) {
    all.vars(rlang::quo_get_expr(q))
  })))

  vars[vars != "."]
}

#' The stage of a design that lists a reserve, or `NA`
#' @noRd
reserve_stage_of <- function(design) {
  has <- vapply(
    design$stages,
    function(stage) !is_null(stage$draw_spec$reserve),
    logical(1)
  )
  if (!any(has)) NA_integer_ else which(has)[1]
}

#' The unit identifiers a phase declares, which can link it to the other
#'
#' Only declared columns qualify. They link the phases when a phase-2 stage
#' is drawn from a separate register, whose rows record no phase-1 row
#' position. A `.draw_k` column numbers the hits of a multi-hit stage, but
#' execution removes it from the frame of the next phase, so it can never
#' link the phases. A unit hit twice then repeats its identifier, and
#' `resolve_phase_bridge()` stops with an error on the ambiguous match if
#' phase 2 contains it.
#' @noRd
survey_key_vars <- function(design, stages_executed, df) {
  vars <- unlist(lapply(stages_executed, function(stage_idx) {
    design$stages[[stage_idx]]$clusters$vars
  }))
  unique(vars[!is_samplyr_column(vars)])
}

#' Phase 1's final-stage pool variables, when phase 2 subsamples within them
#'
#' A simple random subsample of a simple random sample is a simple random
#' sample. So a phase 2 drawn with equal probability, without clusters, within
#' each final-stage pool of a phase 1 whose final stage is drawn on elements the
#' same way, one phase-2 stratum per pool, is phase 1's multi-stage design with
#' a smaller final sample size. Read on the phase-1 rows, which contain the
#' variables of the phase-2 design because they were its frame. `NULL` for any
#' other structure.
#' @noRd
within_pool_subsample_vars <- function(design2, stages2, phase1) {
  if (!is_null(sample_prev_phase(phase1))) {
    return(NULL)
  }
  equal_wor_elements <- function(spec) {
    is_null(spec$clusters) &&
      spec$draw_spec$method %in% c("srswor", "systematic") &&
      is_null(spec$draw_spec$method_type)
  }
  if (
    length(design2$stages) != 1L ||
      !identical(as.integer(stages2), 1L) ||
      !equal_wor_elements(design2$stages[[1]])
  ) {
    return(NULL)
  }
  design1 <- get_design(phase1)
  stages1 <- get_stages_executed(phase1)
  last <- length(design1$stages)
  if (
    !identical(as.integer(stages1), seq_len(last)) ||
      !equal_wor_elements(design1$stages[[last]])
  ) {
    return(NULL)
  }

  # Above a stage that can select a unit more than once, each hit is a
  # separate pool, identified in phase 2 by its recorded hit number.
  hits <- phase_draw_columns(phase1)
  pool_vars <- unique(c(
    collect_ancestor_cluster_vars(design1, last),
    unname(hits),
    design1$stages[[last]]$strata$vars
  ))
  strata2 <- design2$stages[[1]]$strata$vars %||% character(0)
  df1 <- with_phase_draw_columns(as.data.frame(phase1), phase1)
  if (!all(c(pool_vars, strata2) %in% names(df1))) {
    return(NULL)
  }
  n_groups <- function(vars) {
    if (length(vars) == 0L) 1L else nrow(vctrs::vec_unique(df1[vars]))
  }
  n_pools <- n_groups(pool_vars)
  if (
    n_groups(strata2) != n_pools ||
      n_groups(unique(c(pool_vars, strata2))) != n_pools
  ) {
    return(NULL)
  }
  pool_vars
}

#' Design variables that the completed stages must keep
#'
#' Cluster ancestry is already required on the frame. Stratification is not,
#' because a school register can contain `school_type` without the class
#' register repeating it, and the survey export requires it on every row.
#' @noRd
prior_design_carry_vars <- function(design, stage_idx) {
  if (stage_idx <= 1L) {
    return(character(0))
  }
  vars <- character(0)
  for (i in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[i]]
    if (!is_null(spec$strata)) {
      # Declared variance strata travel with the strata they group.
      vars <- c(vars, spec$strata$vars, spec$strata$variance_strata)
    }
  }
  unique(vars)
}
