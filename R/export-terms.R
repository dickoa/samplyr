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
#' none, since the spread between its hits carries the stages below it.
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

#' Warn about strata that hold a single sampled unit.
#'
#' `survey` computes each stratum's variance from the spread of its sampled
#' units, which one unit cannot give. Under its default
#' `survey.lonely.psu = "fail"` it stops when a variance is requested,
#' naming a stratum by internal codes. Warning at export names the stage and
#' the design's own strata instead. A stratum taken whole is a census, which
#' survey accepts, and so is not reported.
#' @param window_split How many of the lonely strata a window's export made
#'   by splitting the design's strata by quota block and the occasions a unit is
#'   active. They cannot be collapsed before export.
#' @param unread From `survey_unread_stages()`: the rows whose strata at each
#'   stage survey's variance never reads, which no singleton there can stop.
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
        "i" = "{window_split} of them come from the window's export, which
               splits each stratum by quota block and by the occasions a unit
               is active at, and not from the design.",
        "i" = "Set {.code options(survey.lonely.psu = \"average\")} to give
               such a stratum the mean variance of the others, or
               {.code \"adjust\"} for a conservative variance that can be
               far larger. See {.topic panel_assignment}."
      )
    } else if (stage_idx != first_stage) {
      above <- stage_idx - 1L
      kept <- if (above == 1L) "1" else paste0("1:", above)
      c(
        "i" = "At a later stage a stratum is the units drawn in one unit of
               the stage above, so a stage that takes one unit per parent,
               such as a person per household, leaves each parent a stratum
               of one.",
        "i" = "Export with {.code stages = {kept}} to carry {token} in the
               totals of the stage above, or set
               {.code options(survey.lonely.psu = \"adjust\")} for the
               conservative treatment."
      )
    } else {
      c(
        "i" = if (declare_hint) {
          "Group such strata with
           {.code stratify_by(..., variance_strata = col)} and execute again
           with the same seed, which draws the same units, or set
           {.code options(survey.lonely.psu = \"adjust\")}."
        } else {
          "Set {.code options(survey.lonely.psu = \"adjust\")} for the
           conservative treatment."
        }
      )
    }
    warn_samplyr(
      c(
        "In {token}, {n_lonely} strat{?um/a} hold{?s/} a single
         sampled unit.",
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
#' survey's two-phase design reads phase 1 without nesting), a cluster
#' stage's first-appearance ids, and a synthesized row
#' id for a final element stage below another stage. A single element stage
#' needs no term. `prefix` separates two-phase columns. Every column added
#' takes a name free in `df` and in `taken`, because the sample already holds
#' the user's columns and a fixed name would overwrite one.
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
    if (length(vars) == 1) {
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

#' A stage's stratum as its linearized term reads, as character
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

#' Strata holding one sampled unit, per represented stage
#'
#' A pool is lonely when it holds one sampling unit and was not taken whole.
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
#' @param count_read Count only the units of rows `unread` leaves read.
#' @return A list named by stage, each a data frame with one row per pool
#'   giving `n_units`, whether the pool was taken whole (`census`) and
#'   whether survey reads none of its rows (`unread`).
#' @noRd
spec_pool_units <- function(spec, stages, unread = NULL, count_read = FALSE) {
  # A single unclustered stage needs no id column: its units are the rows.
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
      # Unsupported stages are refused or demoted before FPC use.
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
  # Units read in pooled variance strata carry no correction at their stage.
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

  # Generated terms take names free in `df` and `taken`.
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
        # Pooled units read with replacement carry no correction.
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
#' Used only by the existing generic bootstrap route for unsupported
#' balanced or spatial variance families. Poisson designs use RWYB directly.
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
#' survey reads `pps` in several ways, and a single rule (truncate to stage 1
#' whenever it is given) treated them alike. `"brewer"` is what samplyr
#' already applies at every PPS stage, so it keeps the multi-stage design.
#' `FALSE` says there is no PPS stage, which is true or a contradiction.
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
      c("{.arg pps} does not fit this design.", "x" = why),
      class = "samplyr_error_pps_argument",
      call = call
    )
  }
  if (identical(pps, "brewer")) {
    if (!has_pps_stage) {
      refuse(
        "{.code pps = \"brewer\"} applies to PPS stages, and this
              design has none. Omit {.arg pps}."
      )
    }
    return(list(kind = "default", pps = NULL))
  }
  if (isFALSE(pps)) {
    if (has_pps_stage) {
      refuse(
        "{.code pps = FALSE} would read the PPS stages' inclusion
              probabilities as equal-probability sampling fractions. Omit
              {.arg pps} for Brewer's approximation."
      )
    }
    return(list(kind = "default", pps = NULL))
  }
  if (!identical(pps, "overton") && !inherits(pps, c("pps_spec", "HR"))) {
    refuse(
      "{.arg pps} takes {.code \"brewer\"}, {.code \"overton\"},
            {.code FALSE}, or an object from {.fn survey::ppsmat},
            {.fn survey::HR} or {.fn survey::poisson_sampling}."
    )
  }
  # These specifications describe stage 1 alone, from its inclusion
  # probabilities, so a PPS stage further down does not justify them.
  first_kind <- survey_stage_kind(design$stages[[stages_executed[1]]]$draw_spec)
  if (identical(first_kind, "wr")) {
    refuse(
      "Stage 1 is drawn with replacement or minimum replacement, so its
            rows carry expected hits, not the inclusion probabilities
            {.arg pps} needs. Omit {.arg pps} for the with-replacement
            export."
    )
  }
  first_mos <- design$stages[[stages_executed[1]]]$draw_spec$mos
  pps_first <- identical(first_kind, "pps_wor") ||
    (identical(first_kind, "rs_poisson") && !is_null(first_mos))
  if (!pps_first) {
    refuse(
      "{.arg pps} describes an unequal-probability stage 1, and
            stage 1 of this design is not one. Omit {.arg pps}."
    )
  }
  # Overton and HR assume a fixed sample size, which a Poisson stage lacks.
  if (identical(first_kind, "rs_poisson") && !inherits(pps, "pps_spec")) {
    refuse(
      "Stage 1 is drawn by Poisson sampling, whose sample size is
            random. {.code \"overton\"} and {.fn survey::HR} assume a
            fixed size and would leave that part out of the variance.
            Omit {.arg pps} for the exact Poisson variance, or pass
            {.fn survey::ppsmat} or {.fn survey::poisson_sampling}."
    )
  }
  # survey builds the Overton and HR matrix for an unstratified stage only,
  # and the export puts certainty units in a stratum of their own.
  cert_col <- stage_column("certainty", stages_executed[1])
  why <- if (!is_null(design$stages[[stages_executed[1]]]$strata)) {
    "Stage 1 is stratified"
  } else if (cert_col %in% names(df) && any(df[[cert_col]] %in% TRUE)) {
    "Stage 1 has units taken with certainty, which the export places in a
     stratum of their own"
  }
  if (!inherits(pps, "pps_spec") && !is_null(why)) {
    refuse(paste0(
      why,
      ", and {.pkg survey} computes {.code \"overton\"} and
       {.fn survey::HR} on an unstratified stage only. Omit {.arg pps} for
       Brewer's approximation, or pass {.fn survey::ppsmat}."
    ))
  }
  # poisson_sampling() is ppscov() on a diagonal matrix: independent
  # selections, which a fixed-size stage does not have.
  poisson_spec <- inherits(pps, "ppsdcheck") &&
    inherits(pps$dcheck, "ddiMatrix")
  if (identical(first_kind, "pps_wor") && poisson_spec) {
    refuse(
      "Stage 1 selects a fixed number of units, so its selections are
            not independent. {.fn survey::poisson_sampling} treats them as
            independent and would add the variance of a random sample
            size. Omit {.arg pps} for Brewer's approximation, or pass
            {.code \"overton\"}, {.fn survey::HR} or
            {.fn survey::ppsmat}."
    )
  }
  if (inherits(pps, "pps_spec")) {
    first <- design$stages[[stages_executed[1]]]
    if (!is_null(first$clusters)) {
      n_units <- nrow(unique(df[, first$clusters$vars, drop = FALSE]))
      if (nrow(df) > n_units) {
        abort_samplyr(
          c(
            "A {.arg pps} matrix needs one row per stage-1 unit.",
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

#' Resolve the pps argument for as_svydesign.
#'
#' Single-phase only: exact Poisson variance for single-stage element
#' sampling, refusal for other Poisson designs, Brewer for fixed-size PPS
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
          "A sampled joint matrix cannot establish full pair positivity for systematic PPS.",
          "i" = "Zero or very small population pair probabilities can make the {.pkg survey} variance unavailable or unstable.",
          "i" = "Inspect the full population joint matrix before relying on this variance estimate."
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
          "Cannot export a clustered random-size Poisson design with multiple rows per sampled cluster via {.fn as_svydesign}.",
          "i" = "{.pkg survey}'s {.fn poisson_sampling} estimator treats rows as independent and does not honor within-cluster correlation.",
          "i" = "Use {.code as_svrepdesign(type = \"rwyb\")} to replicate the independent Poisson cluster selections."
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
      "Cannot export method{?s} {.val {unsupported_methods}} via {.fn as_svydesign}.",
      "i" = "No linearization variance estimator is available for this method and its declared constraints.",
      "i" = "Use {.code as_svrepdesign(type = \"subbootstrap\")} for a bootstrap approximation."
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
      "Cannot export the custom random-size method {.val {draw_spec$method}} via {.fn as_svydesign}.",
      "i" = "The method is registered with {.code fixed_size = FALSE}, so the sample size is random. {.pkg survey}'s Poisson variance estimator assumes selections are independent across units, which samplyr cannot verify for a custom method.",
      "i" = "If selections are independent (Poisson-type), pass the inclusion probabilities explicitly: {.code as_svydesign(x, pps = survey::poisson_sampling(1 / x$.weight))}.",
      "i" = "To use RWYB replication, register the method with {.code variance_family = \"poisson\"} only if selections are independent."
    ),
    paste0(
      "The custom random-size method ",
      draw_spec$method,
      " is not declared as Poisson sampling"
    ),
    stage = 1L
  )
}

#' Refuse the stages whose method has no linearization variance estimator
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
