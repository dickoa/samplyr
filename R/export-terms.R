#' @noRd
survey_ids_formula <- function(id_vars) {
  if (length(id_vars) == 0) {
    rlang::new_formula(NULL, 1)
  } else {
    survey_formula_from_vars(id_vars)
  }
}

#' Build a one-sided formula without parsing column names as code
#' @noRd
survey_formula_from_vars <- function(vars) {
  if (length(vars) == 0L) {
    abort_samplyr(
      "A survey formula requires at least one variable.",
      call = NULL,
      class = "samplyr_error_survey_argument"
    )
  }
  terms <- lapply(vars, rlang::sym)
  rhs <- Reduce(function(x, y) call("+", x, y), terms)
  rlang::new_formula(NULL, rhs)
}

#' Does the first stage's FPC term state that there is no correction?
#'
#' A with-replacement first stage (or one demoted to that approximation) has
#' no finite population correction, written as an infinite population size
#' on the count scale or a zero sampling fraction on the fraction scale.
#' Linearization reads both. survey's jackknife and Rao-Wu bootstrap
#' conversions do not: the jackknife stops with a missing-value error and the
#' bootstrap returns a standard error of zero. Those conversions use only the
#' first stage's correction, so leaving the term out is exact for them.
#' @noRd
first_stage_uncorrected <- function(df, fpc) {
  if (is_null(fpc$formula) || length(fpc$fpc_vars) == 0) {
    return(FALSE)
  }
  first <- df[[fpc$fpc_vars[1]]]
  all(is.infinite(first)) ||
    (fpc$scale %in% c("fraction", "pi") && all(first == 0))
}

#' The stages of each row that the variance of a survey design never reads
#'
#' survey's compiled variance, which it uses for a design without `pps`,
#' adds the stages below a unit scaled by the unit's sampling fraction and
#' skips them when that fraction is zero. A unit drawn with replacement has
#' a fraction of zero, because the variation between its hits includes the
#' stages below it.
#' Under `options(survey.ultimate.cluster = TRUE)` survey reads stage 1
#' alone. Its R variance, used for a `pps` design, after a calibration by
#' stage or under `options(survey.use_rcpp = FALSE)`, computes every stage
#' before scaling it, so a stratum of one unit stops it at any stage.
#' @param n_rows The rows of the spec the design was built from.
#' @return A logical matrix with one row per data row and one column per
#'   identifier stage, `TRUE` where survey reads none of that stage, or `NULL`
#'   when it reads every stage, has no correction term to read the fractions
#'   from, or the design's rows do not match the spec.
#' @noRd
survey_unread_stages <- function(svy, n_rows) {
  n_stages <- NCOL(svy$cluster)
  if (n_stages < 2L || !identical(nrow(svy$variables), as.integer(n_rows))) {
    return(NULL)
  }
  out <- matrix(FALSE, n_rows, n_stages)
  if (isTRUE(getOption("survey.ultimate.cluster"))) {
    out[, -1L] <- TRUE
    return(out)
  }
  popsize <- svy$fpc$popsize
  if (
    is_null(popsize) ||
      !isFALSE(svy$fpc$pps) ||
      !isTRUE(getOption("survey.use_rcpp"))
  ) {
    return(NULL)
  }
  zero <- svy$fpc$sampsize / popsize == 0
  for (p in 2:n_stages) {
    out[, p] <- rowSums(zero[, seq_len(p - 1L), drop = FALSE]) > 0
  }
  out
}

#' Warn about strata that contain a single sampled unit.
#'
#' `survey` computes the variance of each stratum from the variation between
#' its sampled units, which requires two units. Under its default
#' `survey.lonely.psu = "fail"`, survey stops with an error when a variance is
#' requested and identifies the stratum by internal codes. The warning at
#' export identifies the stage and the design strata instead. A take-all
#' stratum is a census, which survey accepts, and so is not reported.
#' @param window_split How many of the lonely strata a window's export made
#'   by splitting the design's strata by quota block and the occasions a unit is
#'   active. They cannot be collapsed before export.
#' @param unread From `survey_unread_stages()`: the rows whose strata at each
#'   stage survey's variance never reads, where a singleton cannot stop the
#'   variance computation.
#'   `NULL` reads every stage.
#' @noRd
warn_lonely_strata <- function(
  spec,
  design,
  id_stage_indices,
  window_split = 0L,
  unread = NULL,
  declare_hint = TRUE,
  call = caller_env()
) {
  if (!identical(getOption("survey.lonely.psu", "fail"), "fail")) {
    return(invisible(NULL))
  }
  lonely <- spec_singletons(spec, id_stage_indices, unread)
  first_stage <- c(id_stage_indices, spec$stages[1])[1L]
  for (stage_idx in as.integer(names(lonely)[lonely > 0L])) {
    n_lonely <- lonely[[as.character(stage_idx)]]
    token <- stage_token(design, stage_idx)
    hint <- if (window_split > 0L && stage_idx == first_stage) {
      c(
        "i" = "{window_split} of them are formed in the export of the window,
               in which each stratum is split by quota block and by the
               occasions at which a unit is active, and not in the design.",
        "i" = "Set {.code options(survey.lonely.psu = \"average\")} to give
               such a stratum the mean variance of the other strata, or {.code
               \"adjust\"} to center it at the grand mean, which can give a
               much larger variance. See {.topic panel_assignment}."
      )
    } else if (stage_idx != first_stage) {
      above <- stage_idx - 1L
      kept <- if (above == 1L) "1" else paste0("1:", above)
      c(
        "i" = "At a later stage, a stratum is the set of units drawn within one
               unit of the stage above, so with one unit drawn per parent, such
               as one person per household, each parent is a stratum of one
               unit.",
        "i" = "Export with {.code stages = {kept}} to include the variance of
               {token} in the totals of the stage above, or set {.code
               options(survey.lonely.psu = \"adjust\")} to center such strata
               at the grand mean."
      )
    } else {
      c(
        "i" = if (declare_hint) {
          "Collapse such strata into variance strata with {.code
           stratify_by(..., variance_strata = col)} and execute the design
           again with the same seed, which selects the same units, or set
           {.code options(survey.lonely.psu = \"adjust\")}."
        } else {
          "Set {.code options(survey.lonely.psu = \"adjust\")} to center such
           strata at the grand mean."
        }
      )
    }
    warn_samplyr(
      c(
        "In {token}, {n_lonely} strat{?um/a} ha{?s/ve} a single sampled unit.",
        "i" = "{.pkg survey} cannot estimate a variance from one unit and,
               under its default {.code survey.lonely.psu = \"fail\"},
               stops when a standard error is requested.",
        hint
      ),
      class = "samplyr_warning_lonely_psu",
      stage = stage_idx,
      n_strata = n_lonely,
      call = call
    )
  }
  invisible(NULL)
}

#' Survey sampling-unit terms from the per-stage description
#'
#' One identifier term per represented stage: a with-replacement stage's draw
#' identifier (made unique across its strata when it restarts in each, since
#' `survey::twophase()` reads phase 1 without nesting), a cluster
#' stage's first-appearance ids, and a synthesized row
#' id for a final element stage below another stage. A single element stage
#' has no term. `prefix` separates two-phase columns. Every added column has
#' a name free in `df` and in `taken`, because the sample already contains
#' the user's columns and a fixed name could overwrite one.
#' @noRd
spec_survey_ids <- function(
  spec,
  df,
  synthesize_unclustered = TRUE,
  prefix = "",
  taken = character(0),
  call = rlang::caller_env()
) {
  id_vars <- character(0)
  stage_indices <- integer(0)
  n_exec <- length(spec$stages)

  for (entry in spec$stage) {
    stage_idx <- entry$stage
    if (identical(entry$unit$kind, "draw")) {
      id_var <- entry$unit$source
      if (
        vctrs::vec_unique_count(entry$unit$id) >
          vctrs::vec_unique_count(df[[id_var]])
      ) {
        id_var <- free_name(
          c(names(df), taken),
          paste0(".", prefix, "draw_", stage_idx)
        )
        df[[id_var]] <- entry$unit$id
      }
      id_vars <- c(id_vars, id_var)
      stage_indices <- c(stage_indices, stage_idx)
    } else if (
      identical(entry$unit$kind, "cluster") ||
        (synthesize_unclustered && n_exec > 1L)
    ) {
      if (entry$midstage_element) {
        abort_survey_midstage_element(stage_idx, call = call)
      }
      id_var <- free_name(
        c(names(df), taken),
        paste0(".", prefix, "id_", stage_idx)
      )
      df[[id_var]] <- entry$unit$id
      id_vars <- c(id_vars, id_var)
      stage_indices <- c(stage_indices, stage_idx)
    }
  }

  list(df = df, id_vars = id_vars, stage_indices = stage_indices)
}

#' Survey strata terms from the per-stage description
#'
#' One term per represented stage, aligned with the identifier terms. A
#' stage's term is its single stratification variable, its take-all column,
#' or a synthesized column for their combination. Interior unstratified
#' stages get a constant placeholder and trailing ones are dropped. Columns
#' are added in a fixed order (take-all, then combination, per stage, then
#' the placeholders), because each name is resolved against those already
#' present. `kinds`, `stages` and `sources` record what each term is, so later
#' steps never read that back from a column name.
#' @noRd
spec_survey_strata <- function(
  spec,
  df,
  id_stage_indices = integer(0),
  prefix = "",
  taken = character(0)
) {
  first_stage_idx <- spec$stages[1]
  term_stages <- if (length(id_stage_indices) == 0) {
    first_stage_idx
  } else {
    id_stage_indices
  }

  n_terms <- length(term_stages)
  terms <- rep(NA_character_, n_terms)
  kinds <- rep(NA_character_, n_terms)
  sources <- vector("list", n_terms)
  for (i in seq_along(term_stages)) {
    stage_idx <- term_stages[i]
    strata <- spec$stage[[as.character(stage_idx)]]$strata
    vars <- strata$user
    has_certainty <- !is_null(strata$certainty)
    if (has_certainty) {
      base <- if (stage_idx == first_stage_idx) {
        paste0(".", prefix, "cert_stratum")
      } else {
        paste0(".", prefix, "cert_stratum_", stage_idx)
      }
      cert_var <- free_name(c(names(df), taken), base)
      df[[cert_var]] <- certainty_labels(strata$certainty)
      vars <- c(vars, cert_var)
    }
    if (length(vars) == 0) {
      next
    }
    sources[[i]] <- vars
    # A placeholder row has no stratum below its unit, and survey rejects NA.
    if (length(vars) == 1 && !anyNA(df[[vars]])) {
      terms[i] <- vars
      kinds[i] <- if (has_certainty) "certainty" else "user"
    } else {
      combined <- free_name(
        c(names(df), taken),
        paste0(".", prefix, "strata_", stage_idx)
      )
      df[[combined]] <- strata$id
      terms[i] <- combined
      kinds[i] <- "combined"
    }
  }

  last_stratified <- max(c(0L, which(!is.na(terms))))
  keep <- seq_len(last_stratified)
  terms <- terms[keep]
  kinds <- kinds[keep]
  sources <- sources[keep]
  for (i in seq_along(terms)) {
    if (is.na(terms[i])) {
      placeholder <- free_name(
        c(names(df), taken),
        paste0(".", prefix, "strata_all_", term_stages[i])
      )
      df[[placeholder]] <- "all"
      terms[i] <- placeholder
      kinds[i] <- "placeholder"
    }
  }

  list(
    df = df,
    formula = if (length(terms) == 0) NULL else survey_formula_from_vars(terms),
    vars = terms,
    kinds = kinds,
    stages = term_stages[keep],
    sources = sources
  )
}

#' @noRd
certainty_labels <- function(certainty) {
  ifelse(certainty, "certainty", "probability")
}

#' A stage's stratum as read in its linearized term, as character
#'
#' The single stratification variable, the take-all labels, or the ids of
#' their combination, which is what `spec_survey_strata()` writes. NULL for
#' an unstratified stage.
#' @noRd
spec_strata_labels <- function(entry, df) {
  strata <- entry$strata
  n_vars <- length(strata$user) + !is_null(strata$certainty)
  if (n_vars == 0L) {
    return(NULL)
  }
  if (n_vars > 1L) {
    return(as.character(strata$id))
  }
  if (!is_null(strata$certainty)) {
    return(certainty_labels(strata$certainty))
  }
  as.character(df[[strata$user]])
}

#' Strata with one sampled unit, per represented stage
#'
#' A pool is lonely when it contains one sampling unit and is not a census.
#' A census pool is exempt, since survey accepts it, and so is a pool whose
#' rows survey's variance never reads (`unread`, as in
#' `spec_pool_units()`). With `count_read`, only the units of rows it reads
#' are counted.
#' @return Named integer, the number of lonely pools per stage.
#' @noRd
spec_singletons <- function(spec, stages, unread = NULL, count_read = FALSE) {
  vapply(
    spec_pool_units(spec, stages, unread, count_read),
    function(pools) {
      sum(pools$n_units == 1L & !pools$census & !pools$unread)
    },
    integer(1)
  )
}

#' Sampled units in each pool, per represented stage
#'
#' Pools are strata within the units selected at the stages above. With no
#' identifier stage, the single element stage is scanned.
#' @param unread `NULL`, or a logical matrix with one row per row of the
#'   spec and one column per stage of `stages`, `TRUE` where survey's
#'   variance never reads that stage of the row.
#' @param count_read Count only the units of rows that `unread` does not
#'   mark.
#' @return A list named by stage, each a data frame with one row per pool
#'   giving `n_units`, whether the pool is a census (`census`) and
#'   whether survey reads none of its rows (`unread`).
#' @noRd
spec_pool_units <- function(spec, stages, unread = NULL, count_read = FALSE) {
  # A single unclustered stage has no id column because its units are the rows.
  if (length(stages) == 0) {
    stages <- spec$stages[1]
  }
  n <- spec$n_rows
  parent <- rep(1L, n)
  out <- list()
  for (stage_idx in stages) {
    entry <- spec$stage[[as.character(stage_idx)]]
    stratum <- entry$strata$id %||% rep(1L, n)
    pool <- group_ids(
      data.frame(parent = parent, stratum = stratum),
      c("parent", "stratum")
    )
    # A cluster lies inside one stratum, but the draw number that names a
    # unit drawn with replacement restarts in each stratum.
    unit <- group_ids(
      data.frame(parent = parent, stratum = stratum, unit = entry$unit$id),
      c("parent", "stratum", "unit")
    )
    pos <- match(stage_idx, stages)
    read <- if (count_read && !is_null(unread)) !unread[, pos] else rep(TRUE, n)
    first <- read & !duplicated(ifelse(read, unit, NA_integer_))
    n_units <- tabulate(pool[first], nbins = max(c(0L, pool)))
    row_census <- entry$census_rows %||%
      if (identical(entry$kind, "wr")) {
        # Expected hits of one are no census, a declared certainty unit is.
        !is.na(entry$certainty %||% rep(FALSE, n)) &
          (entry$certainty %||% rep(FALSE, n))
      } else {
        is_certainty_probability(entry$prob %||% rep(0, n))
      }
    census <- as.vector(tapply(
      row_census,
      factor(pool, levels = seq_along(n_units)),
      all
    ))
    skipped <- if (is_null(unread)) {
      rep(FALSE, length(n_units))
    } else {
      as.vector(tapply(
        unread[, pos],
        factor(pool, levels = seq_along(n_units)),
        all
      ))
    }
    out[[as.character(stage_idx)]] <- data.frame(
      n_units = n_units,
      census = as.logical(census),
      unread = as.logical(skipped)
    )
    parent <- unit
  }
  out
}

#' Per-stage FPC terms.
#'
#' Aligns one term per ID stage. Uses counts by default, a common fraction
#' scale in multi-stage PPS designs, and the legacy probability scale for one
#' represented PPS stage.
#' @noRd
survey_fpc_info <- function(
  df,
  design,
  stages_executed,
  id_stage_indices,
  taken = character(0)
) {
  rlang::local_error_call(caller_env())
  later_poisson <- stages_executed[-1L][vapply(
    stages_executed[-1L],
    function(i) {
      identical(survey_stage_kind(design$stages[[i]]$draw_spec), "rs_poisson")
    },
    logical(1)
  )]
  if (length(later_poisson)) {
    abort_problem(multistage_poisson_later_problem(
      later_poisson[[1]],
      stage_token(design, later_poisson[[1]])
    ))
  }
  fpc_stage_indices <- if (length(id_stage_indices) == 0) {
    stages_executed[1]
  } else {
    id_stage_indices
  }

  first_executed <- stages_executed[1]

  stage_kind <- vapply(
    fpc_stage_indices,
    function(stage_idx) {
      kind <- survey_stage_kind(design$stages[[stage_idx]]$draw_spec)
      # Unsupported stages are rejected or demoted before FPC use.
      if (kind %in% c("rs_poisson", "unsupported")) {
        if (identical(stage_idx, first_executed)) {
          paste0(kind, "_first")
        } else {
          paste0(kind, "_later")
        }
      } else {
        kind
      }
    },
    character(1)
  )

  has_pps_wor <- any(stage_kind == "pps_wor")
  has_rs_poisson_stage1 <- any(stage_kind == "rs_poisson_first")
  # Units read in collapsed variance strata have no correction at their stage.
  collapsed <- lapply(fpc_stage_indices, function(stage_idx) {
    flags <- stage_variance_strata(df, design, stage_idx)$collapsed
    if (any(flags)) flags
  })
  any_collapsed <- any(!vapply(collapsed, is_null, logical(1)))
  # Certainty units of a stage drawn with replacement are a census.
  wr_certain <- lapply(fpc_stage_indices, function(stage_idx) {
    flag <- df[[stage_column("certainty", stage_idx)]]
    if (!is_null(flag) && any(flag %in% TRUE)) flag %in% TRUE
  })

  needs_pi <- has_pps_wor ||
    any_collapsed ||
    any(!vapply(wr_certain, is_null, logical(1))) ||
    has_rs_poisson_stage1 ||
    any(stage_kind == "unsupported_first")
  scale <- if (needs_pi && length(fpc_stage_indices) > 1L) {
    "fraction"
  } else if (needs_pi) {
    "pi"
  } else {
    "count"
  }

  # Generated terms have names not used in `df` or `taken`.
  add_term <- function(base, value) {
    name <- free_name(c(names(df), taken), base)
    df[[name]] <<- value
    name
  }
  fpc_vars <- character(0)
  for (i in seq_along(fpc_stage_indices)) {
    stage_idx <- fpc_stage_indices[i]
    kind <- stage_kind[i]
    weight_col <- stage_column("weight", stage_idx)
    fpc_col <- stage_column("fpc", stage_idx)

    if (identical(kind, "wr") && !is_null(wr_certain[[i]])) {
      # Sampling fraction one for the take-all stratum, none for the draws.
      fpc_vars <- c(
        fpc_vars,
        add_term(
          paste0(".fpc_pi_", stage_idx),
          as.numeric(wr_certain[[i]])
        )
      )
      next
    }
    if (kind %in% c("wr", "unsupported_later")) {
      fpc_vars <- c(
        fpc_vars,
        if (scale == "fraction") {
          add_term(paste0(".fpc_f0_", stage_idx), 0)
        } else {
          add_term(paste0(".fpc_inf_", stage_idx), Inf)
        }
      )
      next
    }

    if (kind %in% c("pps_wor", "rs_poisson_first", "unsupported_first")) {
      prob <- 1 / df[[weight_col]]
      if (!is_null(collapsed[[i]])) {
        # Units of collapsed strata read with replacement have no correction.
        prob[collapsed[[i]]] <- 0
      }
      fpc_vars <- c(
        fpc_vars,
        add_term(paste0(".fpc_pi_", stage_idx), prob)
      )
      next
    }

    # Equal-probability WOR.
    if (scale == "fraction" || !is_null(collapsed[[i]])) {
      fraction <- 1 / df[[weight_col]]
      if (!is_null(collapsed[[i]])) {
        fraction[collapsed[[i]]] <- 0
      }
      fpc_vars <- c(
        fpc_vars,
        add_term(paste0(".fpc_f_", stage_idx), fraction)
      )
    } else if (fpc_col %in% names(df)) {
      fpc_vars <- c(fpc_vars, fpc_col)
    } else {
      # Keep an infinite FPC term when its population count is absent.
      fpc_vars <- c(fpc_vars, add_term(paste0(".fpc_inf_", stage_idx), Inf))
    }
  }

  fpc_formula <- if (length(fpc_vars) == 0) {
    NULL
  } else {
    survey_formula_from_vars(fpc_vars)
  }

  list(
    df = df,
    formula = fpc_formula,
    fpc_vars = fpc_vars,
    stage_indices = fpc_stage_indices,
    scale = scale,
    has_pps_wor = has_pps_wor,
    has_rs_poisson_stage1 = has_rs_poisson_stage1
  )
}

#' Demote an unsupported stage-1 variance specification to a WR approximation
#'
#' Used only by the existing generic bootstrap route for unsupported balanced or
#' spatial variance families. Poisson designs are exported with RWYB directly.
#' @noRd
survey_demote_rs_poisson_stage1 <- function(df, fpc, first_idx) {
  pi_col <- fpc$fpc_vars[match(first_idx, fpc$stage_indices)]
  # No correction is zero fraction or infinite population.
  if (identical(fpc$scale, "fraction")) {
    inf_col <- free_name(names(df), paste0(".fpc_f0_", first_idx))
    df[[inf_col]] <- 0
  } else {
    inf_col <- free_name(names(df), paste0(".fpc_inf_", first_idx))
    df[[inf_col]] <- Inf
  }
  df[[pi_col]] <- NULL
  fpc$fpc_vars <- ifelse(fpc$fpc_vars == pi_col, inf_col, fpc$fpc_vars)
  fpc$formula <- if (length(fpc$fpc_vars) == 0) {
    NULL
  } else {
    survey_formula_from_vars(fpc$fpc_vars)
  }
  fpc$has_rs_poisson_stage1 <- FALSE
  list(df = df, fpc = fpc)
}

#' Classify a user's `pps` argument for the single-phase export
#'
#' survey reads `pps` in several ways, so the values are classified
#' separately. `"brewer"` is the approximation samplyr already applies at
#' every PPS stage, so it keeps the multi-stage design. `FALSE` states that
#' there is no PPS stage, which is true or a contradiction.
#' `"overton"`, `HR()` and the matrix objects are survey's single-stage
#' specifications. The matrix objects (`ppsmat()`, `poisson_sampling()`) are
#' indexed by row, so they need one row per stage-1 unit: with several, survey
#' fails ("incorrect length for 'group'") or, row-expanded, reads the matrix
#' diagonal as the weights.
#'
#' @return list(kind = "default" | "single_stage", pps = the value to forward
#'   to the resolver, NULL for the default).
#' @noRd
survey_user_pps <- function(
  pps,
  design,
  stages_executed,
  df,
  call = caller_env()
) {
  if (is_null(pps)) {
    return(list(kind = "default", pps = NULL))
  }
  has_pps_stage <- any(vapply(
    stages_executed,
    function(i) {
      identical(survey_stage_kind(design$stages[[i]]$draw_spec), "pps_wor")
    },
    logical(1)
  ))
  refuse <- function(why) {
    abort_samplyr(
      c("{.arg pps} cannot be used with this design.", "x" = why),
      class = "samplyr_error_pps_argument",
      call = call
    )
  }
  if (identical(pps, "brewer")) {
    if (!has_pps_stage) {
      refuse(
        "{.code pps = \"brewer\"} requires a fixed-size stage drawn with
         unequal probabilities without replacement, and this design has none.
         Omit {.arg pps}."
      )
    }
    return(list(kind = "default", pps = NULL))
  }
  if (isFALSE(pps)) {
    if (has_pps_stage) {
      refuse(
        "With {.code pps = FALSE}, the inclusion probabilities of the PPS
         stages would be treated as equal-probability sampling fractions. Omit
         {.arg pps} for Brewer's approximation."
      )
    }
    return(list(kind = "default", pps = NULL))
  }
  if (!identical(pps, "overton") && !inherits(pps, c("pps_spec", "HR"))) {
    refuse(
      "{.arg pps} must be {.code \"brewer\"}, {.code \"overton\"}, {.code
       FALSE}, or an object from {.fn survey::ppsmat}, {.fn survey::HR} or {.fn
       survey::poisson_sampling}."
    )
  }
  # These specifications describe stage 1 alone, from its inclusion
  # probabilities, so a PPS stage further down does not justify them.
  first_kind <- survey_stage_kind(design$stages[[stages_executed[1]]]$draw_spec)
  if (identical(first_kind, "wr")) {
    refuse(
      "Stage 1 is drawn with replacement or minimum replacement, so its weights
       are expected numbers of hits, not the inclusion probabilities that {.arg
       pps} requires. Omit {.arg pps} for the export with replacement."
    )
  }
  first_mos <- design$stages[[stages_executed[1]]]$draw_spec$mos
  pps_first <- identical(first_kind, "pps_wor") ||
    (identical(first_kind, "rs_poisson") && !is_null(first_mos))
  if (!pps_first) {
    refuse(
      "{.arg pps} requires a stage 1 drawn with unequal probabilities without
       replacement, or by Poisson sampling with a measure of size. Omit {.arg
       pps}."
    )
  }
  # Overton and HR assume a fixed sample size, which a Poisson stage lacks.
  if (identical(first_kind, "rs_poisson") && !inherits(pps, "pps_spec")) {
    refuse(
      "Stage 1 is drawn by Poisson sampling, whose sample size is random.
       {.code \"overton\"} and {.fn survey::HR} assume a fixed sample size and
       would omit the variance of the sample size. Omit {.arg pps} for the
       exact Poisson variance, or pass an object from {.fn survey::ppsmat} or
       {.fn survey::poisson_sampling}."
    )
  }
  # survey builds the Overton and HR matrix for an unstratified stage only,
  # and the export puts certainty units in a separate stratum.
  cert_col <- stage_column("certainty", stages_executed[1])
  why <- if (!is_null(design$stages[[stages_executed[1]]]$strata)) {
    "Stage 1 is stratified"
  } else if (cert_col %in% names(df) && any(df[[cert_col]] %in% TRUE)) {
    "Stage 1 has units selected with certainty, which are placed in a separate
     stratum in the export"
  }
  if (!inherits(pps, "pps_spec") && !is_null(why)) {
    refuse(paste0(
      why,
      ", and {.pkg survey} computes {.code \"overton\"} and {.fn survey::HR}
       for an unstratified stage only. Omit {.arg pps} for Brewer's
       approximation, or pass an object from {.fn survey::ppsmat}."
    ))
  }
  # poisson_sampling() is ppscov() on a diagonal matrix: independent
  # selections, which a fixed-size stage does not have.
  poisson_spec <- inherits(pps, "ppsdcheck") &&
    inherits(pps$dcheck, "ddiMatrix")
  if (identical(first_kind, "pps_wor") && poisson_spec) {
    refuse(
      "Stage 1 has a fixed sample size, so its selections are not independent.
       {.fn survey::poisson_sampling} treats them as independent and would add
       the variance of a random sample size. Omit {.arg pps} for Brewer's
       approximation, or pass {.code \"overton\"}, {.fn survey::HR} or an
       object from {.fn survey::ppsmat}."
    )
  }
  if (inherits(pps, "pps_spec")) {
    first <- design$stages[[stages_executed[1]]]
    if (!is_null(first$clusters)) {
      n_units <- nrow(unique(df[, first$clusters$vars, drop = FALSE]))
      if (nrow(df) > n_units) {
        abort_samplyr(
          c(
            "A {.arg pps} matrix requires one row per stage-1 unit.",
            "x" = "This sample has {nrow(df)} rows for {n_units} stage-1
                   unit{?s}, and {.pkg survey} indexes the matrix by row.",
            "i" = "Omit {.arg pps} for Brewer's approximation at every
                   stage, or use {.code as_svrepdesign(x, type = \"rwyb\")}."
          ),
          class = "samplyr_error_pps_rows_per_psu",
          call = call
        )
      }
    }
  }
  list(kind = "single_stage", pps = pps)
}

#' Stop on the Sen-Yates-Grundy variance for a Poisson stage 1
#'
#' The Sen-Yates-Grundy form is a sum over pairs of units, weighted by their
#' covariances, which are all zero under independent selection, so survey
#' returns a variance of zero. survey matches `variance` with `match.arg()`,
#' so a partial value is resolved the same way here.
#' @noRd
check_poisson_variance_arg <- function(
  variance,
  design,
  stage,
  call = caller_env()
) {
  yg <- is.character(variance) &&
    length(variance) == 1L &&
    identical(pmatch(variance, c("HT", "YG")), 2L)
  poisson <- identical(
    survey_stage_kind(design$stages[[stage]]$draw_spec),
    "rs_poisson"
  )
  if (!yg || !poisson) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.code variance = \"YG\"} cannot be used when stage 1 is drawn by
       Poisson sampling.",
      "x" = "The units of a Poisson stage are selected independently, so the
             Sen-Yates-Grundy form, a sum over pairs of units weighted by their
             covariances, gives a variance of zero.",
      "i" = "Omit {.arg variance}, or set {.code variance = \"HT\"}."
    ),
    class = "samplyr_error_survey_argument",
    call = call
  )
}

#' Stop on a joint matrix that does not describe the rows of the export
#'
#' survey reads the matrix by row position. The diagonal must equal the
#' stage-1 inclusion probabilities of the rows in export order, the matrix
#' must be symmetric with finite entries, and the joint probability of two
#' units must satisfy `joint_probability_problem()`. Equal
#' probabilities leave a permutation among their units undetected.
#' @noRd
check_joint_matrix <- function(pps, df, stage, call = caller_env()) {
  pij <- as.matrix(pps$pij)
  prob <- 1 / df[[stage_column("weight", stage)]]
  n <- nrow(df)
  tol <- 1e-6
  problem <- if (!is.numeric(pij) || !identical(dim(pij), c(n, n))) {
    "The matrix has {nrow(pij)} row{?s} and {ncol(pij)} column{?s} for
     {n} sampled unit{?s}."
  } else if (!all(is.finite(pij))) {
    "The matrix has missing or infinite entries."
  } else if (any(abs(pij - t(pij)) > tol * pmax(abs(pij), 1))) {
    "The matrix is not symmetric."
  } else if (any(abs(diag(pij) - prob) > tol * prob)) {
    "Its diagonal differs from the stage-1 inclusion probabilities of the
     sample rows, in row order."
  } else {
    pairs <- which(row(pij) != col(pij), arr.ind = TRUE)
    joint_probability_problem(
      pij[pairs],
      prob[pairs[, 1]],
      prob[pairs[, 2]]
    )
  }
  if (is_null(problem)) {
    return(invisible(NULL))
  }
  abort_pps_mismatch(
    cli::format_inline(problem),
    "Compute the matrix with {.code joint_expectation(x)} on the sample as it
     is exported, after any reordering or filtering of its rows.",
    call = call
  )
}

#' Stop on a covariance object that does not describe the rows of the export
#'
#' `survey::ppscov()` gives a matrix of covariances of the selection
#' indicators, divided by the joint probabilities with `weighted = TRUE`, as
#' in `survey::poisson_sampling()`. survey reads it by row position. The
#' diagonal must come from the stage-1 inclusion probabilities of the rows in
#' export order, and the joint probability of each pair, recovered from its
#' covariance, must satisfy `joint_probability_problem()`. A covariance of
#' zero satisfies it, so only the other entries are read, and the diagonal
#' matrix of a large Poisson sample is never expanded.
#' @noRd
check_pps_covariance <- function(pps, df, stage, call = caller_env()) {
  weighted <- inherits(pps, "ppsdcheck")
  cov <- if (weighted) pps$dcheck else pps$delta
  prob <- 1 / df[[stage_column("weight", stage)]]
  n <- nrow(df)
  expected <- if (weighted) 1 - prob else prob * (1 - prob)
  problem <- if (!identical(as.integer(dim(cov)), c(n, n))) {
    "The matrix has {nrow(cov)} row{?s} and {ncol(cov)} column{?s} for
     {n} sampled unit{?s}."
  } else {
    given <- as.numeric(Matrix::diag(cov))
    at <- Matrix::which(is.na(cov) | cov != 0, arr.ind = TRUE)
    at <- at[at[, 1] != at[, 2], , drop = FALSE]
    value <- as.numeric(cov[at])
    if (!all(is.finite(c(given, value)))) {
      "The matrix has missing or infinite entries."
    } else if (any(abs(given - expected) > 1e-6 * expected + 1e-12)) {
      "Its diagonal does not correspond to the stage-1 inclusion
       probabilities of the sample rows, in row order."
    } else {
      p_i <- prob[at[, 1]]
      p_j <- prob[at[, 2]]
      joint <- if (weighted) p_i * p_j / (1 - value) else value + p_i * p_j
      joint_probability_problem(joint, p_i, p_j)
    }
  }
  if (is_null(problem)) {
    return(invisible(NULL))
  }
  abort_pps_mismatch(
    cli::format_inline(problem),
    paste0(
      "Compute the object from the inclusion probabilities of the sample as it
       is exported, {.code 1 / x$",
      stage_column("weight", stage),
      "}."
    ),
    call = call
  )
}

#' Why joint probabilities are impossible for units with these inclusion
#' probabilities, or `NULL`
#'
#' The joint probability of two sampled units is positive and within
#' `max(0, p_i + p_j - 1)` and `min(p_i, p_j)`.
#' @noRd
joint_probability_problem <- function(joint, p_i, p_j, tol = 1e-6) {
  if (!all(is.finite(joint)) || any(joint <= 0)) {
    return(
      "Two units of the sample have a joint inclusion probability of zero or
       below."
    )
  }
  upper <- pmin(p_i, p_j)
  if (any(joint > upper * (1 + tol) | joint < p_i + p_j - 1 - tol)) {
    return(
      "Two units of the sample have a joint inclusion probability outside the
       bounds set by their own inclusion probabilities."
    )
  }
  NULL
}

#' @noRd
abort_pps_mismatch <- function(problem, hint, call) {
  abort_samplyr(
    c(
      "The {.arg pps} object does not match the rows of the sample.",
      "x" = cli_literal(problem),
      "i" = hint
    ),
    class = "samplyr_error_pps_argument",
    call = call
  )
}

#' Stop on a joint matrix for a stage 1 with a stratum of one unit outside
#' certainty
#'
#' With a fixed sample size of one outside certainty, no two units of the
#' stratum are ever selected together, so no unbiased variance estimator
#' exists, and survey's matrix form adds nothing for the stratum.
#' `survey.lonely.psu` does not apply to a design with a matrix. A Poisson
#' stage selects units independently and keeps its variance.
#' @noRd
check_joint_singletons <- function(
  spec,
  id_stage_indices,
  design,
  call = caller_env()
) {
  first_stage <- c(id_stage_indices, spec$stages[1])[1L]
  kind <- survey_stage_kind(design$stages[[first_stage]]$draw_spec)
  if (identical(kind, "rs_poisson")) {
    return(invisible(NULL))
  }
  n_lonely <- sum(spec_singletons(spec, first_stage))
  if (n_lonely == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg pps} cannot give a variance to {stage_token(design, first_stage)},
       where {n_lonely} strat{?um/a} ha{?s/ve} a single unit selected outside
       certainty.",
      "x" = "No two units of such a stratum are selected together, so the
             joint inclusion probabilities give no variance estimator for it,
             and {.pkg survey} would count its variance as zero.",
      "i" = "Omit {.arg pps} for Brewer's approximation, and collapse such
             strata with {.code stratify_by(..., variance_strata = col)} or
             set {.code options(survey.lonely.psu = \"adjust\")}."
    ),
    class = "samplyr_error_pps_argument",
    call = call
  )
}

#' Resolve the pps argument for as_svydesign.
#'
#' Single-phase only: exact Poisson variance for single-stage element
#' sampling, an error for other Poisson designs, Brewer for fixed-size PPS
#' WOR, and FALSE otherwise. Generic bootstraps may relax unsupported
#' balanced or spatial families, but never independent Poisson sampling.
#' @noRd
survey_resolve_pps <- function(
  df,
  design,
  stages_executed,
  fpc,
  user_pps = NULL,
  relax_pps_for_bootstrap = FALSE
) {
  rlang::local_error_call(caller_env())
  if (!is_null(user_pps)) {
    # A user pps object describes stage 1 only.
    if (
      inherits(user_pps, "ppsmat") &&
        identical(
          design$stages[[stages_executed[1]]]$draw_spec$method,
          "pps_systematic"
        )
    ) {
      warn_samplyr(
        c(
          "For systematic PPS sampling, a joint matrix of the sampled units
           does not show whether every pair of population units has a positive
           joint probability.",
          "i" = "With zero or very small joint probabilities in the population,
                 the variance computed by {.pkg survey} can be unavailable or
                 unstable.",
          "i" = "Check the joint matrix of the population before using this
                 variance estimate."
        ),
        class = "samplyr_warning_systematic_ppsmat"
      )
    }
    return(list(pps = user_pps, df = df, fpc = fpc))
  }

  # Unsupported variance families cannot use linearization.
  unsupported_idx <- stages_executed[vapply(
    stages_executed,
    function(i) {
      identical(survey_stage_kind(design$stages[[i]]$draw_spec), "unsupported")
    },
    logical(1)
  )]
  if (length(unsupported_idx) > 0) {
    if (!relax_pps_for_bootstrap) {
      abort_variance_method_unsupported(
        design,
        unsupported_idx,
        call = environment()
      )
    }
    if (stages_executed[1] %in% unsupported_idx) {
      relaxed <- survey_demote_rs_poisson_stage1(df, fpc, stages_executed[1])
      df <- relaxed$df
      fpc <- relaxed$fpc
    }
  }

  if (!fpc$has_rs_poisson_stage1) {
    pps <- if (fpc$has_pps_wor) "brewer" else FALSE
    return(list(pps = pps, df = df, fpc = fpc))
  }

  first_idx <- stages_executed[1]

  if (length(stages_executed) > 1L) {
    abort_problem(multistage_poisson_stage1_problem())
  }

  stage_spec <- design$stages[[first_idx]]
  if (!is_null(stage_spec$clusters)) {
    cluster_vars <- stage_spec$clusters$vars
    n_clusters <- nrow(unique(df[, cluster_vars, drop = FALSE]))
    if (nrow(df) > n_clusters) {
      abort_samplyr(
        c(
          "{.fn as_svydesign} cannot export a clustered Poisson design with
           several rows per sampled cluster.",
          "i" = "The estimator of {.fn survey::poisson_sampling} treats rows as
                 independent and ignores the correlation within clusters.",
          "i" = "Use {.code as_svrepdesign(x, type = \"rwyb\")}, which
                 replicates the independent selections of clusters."
        ),
        class = "samplyr_error_cluster_poisson_export"
      )
    }
  }

  undeclared <- custom_random_wor_problem(stage_spec$draw_spec)
  if (!is_null(undeclared)) {
    abort_problem(undeclared)
  }

  pi_vec <- df[[fpc$fpc_vars[match(first_idx, fpc$stage_indices)]]]
  list(pps = survey::poisson_sampling(pi_vec), df = df, fpc = fpc)
}

#' Poisson sampling below the first stage has no linearization export
#' @noRd
multistage_poisson_later_problem <- function(stage, name) {
  problem(
    "samplyr_error_multistage_poisson_later",
    c(
      "Linearization export cannot represent Poisson sampling at later stages.",
      "i" = "Use {.code as_svrepdesign(x, type = \"rwyb\")} to retain the random sample-size variance."
    ),
    paste0(
      "Poisson sampling at ",
      name,
      " has no linearization export. RWYB keeps its random-size variance"
    ),
    stage = stage
  )
}

#' survey has no multi-stage design with a Poisson first stage
#' @noRd
multistage_poisson_stage1_problem <- function() {
  problem(
    "samplyr_error_multistage_poisson_stage1",
    c(
      "{.pkg survey} does not support multi-stage designs with a random-size Poisson method at stage 1.",
      "i" = "{.pkg survey} rejects multi-stage designs when the {.code pps} argument is set.",
      "i" = "Use {.code as_svrepdesign(type = \"rwyb\")} for independent Poisson replication.",
      "i" = "Or convert each stage separately."
    ),
    "survey has no multi-stage design with a Poisson first stage",
    stage = 1L
  )
}

#' Stages whose method has no linearization variance estimator
#'
#' The message names every such stage's method, and the note the first,
#' at `stage` named `name`.
#' @noRd
variance_method_unsupported_problem <- function(
  unsupported_methods,
  stage,
  name
) {
  problem(
    "samplyr_error_variance_method_unsupported",
    c(
      "{.fn as_svydesign} cannot export method{?s} {.val
       {unsupported_methods}}.",
      "i" = "No linearization variance estimator is available for this method and its declared constraints.",
      "i" = "Use {.code as_svrepdesign(x, type = \"subbootstrap\")} for a
             bootstrap approximation."
    ),
    paste0(
      unsupported_methods[[1]],
      " at ",
      name,
      " has no linearization variance estimator"
    ),
    stage = stage
  )
}

#' A random-size first stage not declared as independent Poisson selections
#'
#' Only methods declaring independent Poisson selections use the Poisson
#' estimator.
#' @noRd
custom_random_wor_problem <- function(draw_spec) {
  declared <- identical(draw_spec$method_variance, "poisson")
  if (draw_spec$method %in% rs_poisson_methods || declared) {
    return(NULL)
  }
  problem(
    "samplyr_error_custom_random_wor_export",
    c(
      "{.fn as_svydesign} cannot export the registered random-size method {.val
       {draw_spec$method}}.",
      "i" = "The method is registered with {.code fixed_size = FALSE}, so its
             sample size is random. The Poisson variance estimator of {.pkg
             survey} assumes independent selections, and the registration does
             not declare them.",
      "i" = "If the selections are independent, pass the inclusion
             probabilities: {.code as_svydesign(x, pps =
             survey::poisson_sampling(1 / x$.weight))}.",
      "i" = "For RWYB replicates, register the method with {.code
             variance_family = \"poisson\"}, which declares independent
             selections."
    ),
    paste0(
      "The custom random-size method ",
      draw_spec$method,
      " is not declared as Poisson sampling"
    ),
    stage = 1L
  )
}

#' Stop with an error for stages whose method has no linearization variance
#' estimator
#' @noRd
abort_variance_method_unsupported <- function(design, stages, call) {
  methods <- vapply(
    stages,
    function(i) design$stages[[i]]$draw_spec$method,
    character(1)
  )
  abort_problem(
    variance_method_unsupported_problem(
      methods,
      stages[[1]],
      stage_token(design, stages[[1]])
    ),
    call = call
  )
}
