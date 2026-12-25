## The inputs of a variance form, from an executed sample

#' The variance input of an executed sample
#'
#' One description of the analysis rows of the sample, stage by stage, for
#' the structured variance forms. The rows are those of `export_rows()` with
#' every level kept, so a selected unit with no lower-stage units remains in
#' its pool as a zero row of weight 0.
#'
#' Per stage:
#' - `pool`: the stratum within the parent unit, a partition of the rows.
#' - `unit`: the stage's sampling unit, numbered across pools. For a stage
#'   drawn with replacement it is the draw occurrence.
#' - `first_order`: `"inclusion"` when `prob` contains inclusion
#'   probabilities, `"expected_hits"` when it contains the expected number
#'   of hits of the unit over all the draws of its pool.
#' - `certain`: the unit was selected with certainty, so it has no separate
#'   term at this stage and its lower stages keep their multiplier.
#' - `multiplier`: the product of the variance factors of the upper stages,
#'   the factor of the term of this stage on the weighted-value scale
#'   (Sarndal, Swensson and Wretman 1992, Result 4.3.1). Below a stage without
#'   replacement it is multiplied by the inclusion probability, or set to
#'   zero in collapsed variance strata. Below a stage drawn with replacement
#'   it is zero, since that term already includes the lower stages, and
#'   below a minimum-replacement stage it is multiplied by
#'   `variance_pmr_multiplier()`. A unit selected with certainty passes it
#'   unchanged.
#' - `active`: the rows whose unit enters the term of this stage.
#' - `block`: the units of one kernel block, the pool, or the parent unit
#'   for a balanced draw made once over the strata of the parent.
#' - `aux`, `spread`: the balancing values and the coordinates of a balanced
#'   or spatial stage, one row per analysis row, with `missing` naming the
#'   columns that the rows of the sample no longer contain.
#' - `pmr`: for a minimum-replacement stage, the hits of each row, the
#'   integer and fractional parts of its expected hits, and whether its unit
#'   has the extra hit (`variance_stage_hits()`). The `unit` of the stage is
#'   then the sampled unit, which contains its hits, and the stages below
#'   keep one parent per hit.
#' @param minimum_replacement The form of a minimum-replacement stage, which
#'   determines the factor it passes to the stages below.
#' @param pps_brewer Whether a Brewer stage's joint probabilities are read
#'   for its pools where they are exact: where the record has them
#'   (`"auto"`), never (`"approximate"`), or as a requirement (`"syg"`).
#' @param pps_joint `FALSE` to read every Brewer, CPS and Sampford stage with
#'   Brewer's approximation and no joint probabilities, as RWYB replicates
#'   do.
#' @param frame The frame of a balanced stage drawn on clusters, whose
#'   balancing values are the clusters' sums over the frame, or NULL.
#' @param landing NULL, or a list with `draws` and `seed`: the covariance
#'   of the balancing totals of a cube at the first stage is then computed
#'   over that many redraws of the design on `frame`.
#' @param notify Whether to warn of the empty units the rows add, `FALSE`
#'   for a sample whose export has already warned.
#' @return A `samplyr_variance_input` with `rows`, `weight`, `zero_from` and
#'   `stages`.
#' @noRd
build_variance_input <- function(
  x,
  minimum_replacement = "approximate",
  pps_brewer = "auto",
  pps_joint = TRUE,
  frame = NULL,
  landing = NULL,
  notify = TRUE,
  call = rlang::caller_env()
) {
  if (!is_null(sample_prev_phase(x))) {
    abort_variance_form(
      "The variance input does not describe two phases yet.",
      call = call
    )
  }
  x <- sample_in_draw_order(x)
  design <- get_design(x)
  stages <- get_stages_executed(x)
  df <- export_rows(
    x,
    design,
    stages,
    every_level = TRUE,
    notify = notify,
    call = call
  )
  zero_from <- attr(df, "zero_from")
  spec <- export_stage_spec(df, design, stages)
  midstage <- Filter(function(e) e$midstage_element, spec$stage)
  if (length(midstage) > 0L) {
    abort_survey_midstage_element(midstage[[1]]$stage, call = call)
  }
  kinds <- vapply(spec$stage, function(e) e$kind, character(1))
  check_empty_pools_recorded(x, any(kinds[-1L] == "rs_poisson"), call = call)
  digest <- read_frame_digest(x)
  multiplier <- rep(1, nrow(df))
  parent <- rep(1L, nrow(df))
  entries <- vector("list", length(stages))
  for (pos in seq_along(stages)) {
    i <- stages[pos]
    entry <- spec$stage[[pos]]
    # User strata only, since certainty units are handled by `certain`.
    strata <- if (length(entry$strata$user)) {
      group_ids(df, entry$strata$user)
    } else {
      rep(1L, nrow(df))
    }
    pool <- group_ids(
      data.frame(parent = parent, stratum = strata),
      c("parent", "stratum")
    )
    unit <- group_ids(
      data.frame(pool = pool, unit = entry$unit$id),
      c("pool", "unit")
    )
    if (
      pos < length(stages) &&
        selected_units_missing(digest, i, unit, zero_from)
    ) {
      abort_samplyr(
        c(
          "Some selected stage-{i} units have no rows in the sample.",
          "i" = "A selected unit counts in the variance between units even
                 when nothing below it was kept, so it cannot be left out."
        ),
        class = "samplyr_error_variance_missing_parents",
        call = call
      )
    }
    wr <- identical(entry$kind, "wr")
    prob <- entry$prob
    certain <- if (wr) {
      flag <- df[[stage_column("certainty", i)]]
      if (is_null(flag)) rep(FALSE, nrow(df)) else flag %in% TRUE
    } else {
      is_certainty_probability(prob)
    }
    draw_spec <- design$stages[[i]]$draw_spec
    # For a method that can select a unit twice, the values are expected
    # hits, whatever its declared variance family.
    check_variance_input_prob(
      prob,
      unit,
      wr || is_multi_hit_method(draw_spec),
      i,
      call
    )
    # A unit of a collapsed variance stratum is read as drawn with replacement.
    collapsed <- entry$strata$collapsed %||% rep(FALSE, nrow(df))
    # A balanced draw with replacement assigns the integer parts too, and its
    # extra hits can exceed one per unit.
    bwr <- wr && is_balanced_wr_draw(draw_spec)
    pmr <- if (has_dependent_hits(draw_spec, entry$kind)) {
      variance_stage_hits(
        x,
        df,
        design,
        i,
        pool,
        unit,
        prob,
        call,
        balanced_wr = bwr,
        real = is.na(zero_from) | zero_from > i
      )
    }
    # The pools where a single extra hit gives the exact form no pair to
    # compare, each read as a sample of one.
    lone <- if (is_null(pmr)) {
      integer(0)
    } else {
      unique(pool[pmr$every_hit & !certain & multiplier > 0])
    }
    if (
      length(lone) > 0L &&
        identical(minimum_replacement, "syg") &&
        !bwr &&
        identical(entry$method, "pps_chromy")
    ) {
      abort_samplyr(
        c(
          "Stage {i} has {length(lone)} strat{?um/a} where a single unit has an
           extra hit.",
          "x" = "The extra hits of such a stratum are a sample of one unit,
                 which has no variance estimator, so
                 {.code minimum_replacement = \"syg\"} has no exact form
                 there.",
          "i" = "{.code minimum_replacement = \"approximate\"} treats every hit
                 of such a stratum as a draw with replacement. Consider combining
                 selection strata before sampling to increase the number of
                 extra hits per stratum."
        ),
        class = "samplyr_error_variance_singleton",
        call = call
      )
    }
    # A minimum-replacement term is over the sampled units, which group their
    # hits, and only a unit with the extra hit enters it.
    term_unit <- if (is_null(pmr)) unit else pmr$unit
    active <- !certain &
      multiplier > 0 &
      (if (is_null(pmr)) TRUE else pmr$extra)
    brewer_only <- !pps_joint &&
      entry$method %in% c(variance_joint_methods, "pps_brewer")
    exact_pmr <- !is_null(pmr) &&
      !bwr &&
      any(active & !pmr$every_hit) &&
      identical(minimum_replacement, "syg") &&
      identical(entry$method, "pps_chromy")
    entries[[pos]] <- list(
      stage = i,
      method = entry$method,
      kind = entry$kind,
      variance_family = if (brewer_only) {
        "pps_brewer"
      } else {
        draw_spec$method_variance
      },
      balanced_and_spread = !is_null(draw_spec$aux) &&
        !is_null(draw_spec$spread),
      systematic = entry$systematic,
      first_order = if (wr) "expected_hits" else "inclusion",
      pool = pool,
      unit = term_unit,
      prob = prob,
      certain = certain,
      collapsed = collapsed,
      multiplier = multiplier,
      active = active,
      pmr = pmr,
      balanced_wr = bwr,
      single_extra_pools = length(lone),
      block = if (variance_one_draw_over_strata(draw_spec, entry)) {
        parent
      } else {
        pool
      },
      aux = variance_stage_aux(df, design, stages, pos, frame),
      bounds = variance_stage_bounds(df, draw_spec$bounds),
      stratum_key = variance_frame_key(df, entry$strata$user),
      landing = if (!is_null(landing) && identical(entry$method, "cube")) {
        variance_landing_covariance(
          x,
          df,
          design,
          stages,
          pos,
          frame,
          landing,
          call
        )
      },
      spread = variance_stage_columns(df, draw_spec$spread),
      joint = if (all(collapsed[active]) || brewer_only) {
        NULL
      } else if (entry$method %in% variance_joint_methods) {
        variance_stage_joint(x, df, design, stages, pos, unit, prob, call)
      } else if (
        identical(entry$method, "pps_brewer") &&
          !identical(pps_brewer, "approximate") &&
          any(tabulate(pool[active & !collapsed & !duplicated(unit)]) >= 2L)
      ) {
        variance_brewer_joint(
          x,
          df,
          design,
          stages,
          pos,
          unit,
          prob,
          call,
          required = identical(pps_brewer, "syg")
        )
      } else if (exact_pmr) {
        # The diagonal contains E(K^2) = a^2 + (2 a + 1) f.
        variance_stage_joint(
          x,
          df,
          design,
          stages,
          pos,
          term_unit,
          pmr$whole^2 + (2 * pmr$whole + 1) * pmr$frac,
          call,
          element = pmr$element
        )
      },
      systematic_draw = is_systematic_draw(draw_spec),
      order = if (is_systematic_draw(draw_spec) && !all(collapsed[active])) {
        variance_stage_order(
          x,
          df,
          design,
          stages,
          pos,
          unit,
          real = is.na(zero_from) | zero_from > i
        )
      }
    )
    # A local mean term has no factor 1 - pi, so it contains the variance of
    # the stages below, as a term with replacement does.
    local_mean <- identical(
      tryCatch(
        variance_stage_family(entries[[pos]], call = NULL),
        samplyr_error = function(e) NULL
      ),
      "local_mean"
    )
    # A certainty unit passes the multiplier unchanged. Other units pass their
    # probability, zero with replacement or a local mean, or the PMR factor.
    multiplier <- multiplier *
      if (bwr) {
        # No later stage samples within these units, so only certainty units
        # pass the multiplier.
        as.numeric(certain)
      } else if (!is_null(pmr)) {
        ifelse(
          certain,
          1,
          ifelse(
            pmr$every_hit,
            0,
            variance_pmr_multiplier(
              pmr$hits,
              pmr$whole,
              pmr$frac,
              minimum_replacement
            )
          )
        )
      } else if (wr || local_mean) {
        as.numeric(certain)
      } else {
        ifelse(collapsed, 0, prob)
      }
    parent <- unit
  }
  structure(
    list(
      rows = df,
      weight = df$.weight,
      zero_from = zero_from,
      stages = entries
    ),
    class = "samplyr_variance_input"
  )
}

#' The order of a sample's rows by `.sample_id`, the order of its draw
#'
#' A variance form assigns its draws to units in the order of the rows, so
#' two exports share their columns only if they read the units in the same
#' order. `.sample_id` numbers the rows as [execute()] returned them and is
#' kept through a reordering, which does not change the sample.
#' @return A permutation of the rows, the identity when `.sample_id` is
#'   absent or does not identify the rows.
#' @noRd
sample_draw_order <- function(x) {
  id <- x[[".sample_id"]]
  if (is_null(id) || anyNA(id) || anyDuplicated(id) > 0L) {
    return(seq_len(nrow(x)))
  }
  order(id)
}

#' A sample with its rows in the order of its draw
#' @noRd
sample_in_draw_order <- function(x) {
  at <- sample_draw_order(x)
  if (!is.unsorted(at)) {
    return(x)
  }
  x[at, ]
}

#' Whether a stage is balanced with replacement
#' @noRd
is_balanced_wr_draw <- function(draw_spec) {
  draw_spec$method %in% balanced_wr_methods
}

#' Whether a method's hits depend on each other
#'
#' Minimum replacement, built in or declared with `variance_family = "pmr"`,
#' and balanced draws with replacement.
#' @noRd
is_dependent_hit_draw <- function(draw_spec) {
  is_pmr_draw(draw_spec) || is_balanced_wr_draw(draw_spec)
}

#' Whether a stage drawn with replacement has hits that depend on each other
#'
#' The variance input reads their hits unit by unit, and a two-phase form
#' does not support them.
#' @noRd
has_dependent_hits <- function(draw_spec, kind) {
  identical(kind, "wr") && is_dependent_hit_draw(draw_spec)
}

#' Whether the hits of a stage are the integer part of the expected hits or
#' one more
#' @noRd
is_pmr_draw <- function(draw_spec) {
  draw_spec$method %in%
    pmr_methods ||
    identical(draw_spec$method_variance, "pmr")
}

#' The hits of a minimum-replacement stage, unit by unit
#'
#' Each hit is a separate row group (`draw`), and the hits of one sampled
#' unit share the unit. A clustered stage identifies the unit by its
#' cluster. An element stage has no such identifier, so the unit is the
#' frame position that the digest records for the row, required only when a
#' unit can be hit twice.
#'
#' A pool where a single unit has an extra hit has no other extra hit to
#' compare it with. Every hit of such a pool is read as a draw
#' (`every_hit`), each a separate unit with one hit. The placeholder row of
#' an empty parent (`real` FALSE) has no frame position and is a separate
#' unit.
#' @return A list of per-row vectors: `unit` (the sampled unit, numbered
#'   across pools), `hits`, `whole`, `frac`, `extra`, `every_hit`, and
#'   `element`, a function giving the element identity of a data frame's
#'   rows, or NULL for a clustered stage.
#' @noRd
variance_stage_hits <- function(
  x,
  df,
  design,
  i,
  pool,
  draw,
  prob,
  call,
  balanced_wr = FALSE,
  real = rep(TRUE, nrow(df))
) {
  parts <- whole_hit_parts(prob)
  whole <- parts$whole
  frac <- parts$frac
  cluster_vars <- design$stages[[i]]$clusters$vars
  element <- NULL
  unit <- if (!is_null(cluster_vars)) {
    group_ids(
      data.frame(pool = pool, df[cluster_vars]),
      c("pool", cluster_vars)
    )
  } else if (all(whole == 0)) {
    draw
  } else {
    element <- variance_hit_element(x, i)
    position <- if (!is_null(element)) element(df)
    # The placeholder of an empty parent is a separate unit.
    if (!is_null(position)) {
      position[!real] <- paste("zero", draw[!real])
    }
    if (is_null(position) || anyNA(position)) {
      abort_samplyr(
        c(
          "Stage {i}'s repeated hits cannot be traced to their units.",
          "x" = "The rows of the sample are not linked to a frame digest, which
                 distinguishes two hits of one unit from two units.",
          "i" = "Use the sample returned by {.fn execute}, with a frame digest."
        ),
        class = "samplyr_error_variance_hits_untraced",
        call = call
      )
    }
    group_ids(
      data.frame(pool = pool, position = position),
      c("pool", "position")
    )
  }
  hits <- as.integer(table(unit[!duplicated(draw)])[as.character(unit)])
  beyond <- if (balanced_wr) {
    frac == 0 & hits > whole
  } else {
    hits > whole + (frac > 0)
  }
  if (any(hits < whole | beyond)) {
    method <- design$stages[[i]]$draw_spec$method
    registered <- identical(
      design$stages[[i]]$draw_spec$method_variance,
      "pmr"
    )
    name <- sondage_method_name(method)
    abort_samplyr(
      c(
        "Stage {i}'s hits are not the integer part of each unit's expected
         hits or one more.",
        if (registered) {
          c(
            "i" = "{.val {method}} is registered with
                   {.code variance_family = \"pmr\"}, which requires these
                   hits.",
            "i" = "Unregister the method with
                   {.code sondage::unregister_method(\"{name}\")}, register
                   it again with the variance family of its selection, and
                   call {.fn draw} and {.fn execute} again."
          )
        } else {
          c(
            "i" = "Use the sample returned by {.fn execute}, with its hit
                   columns unchanged."
          )
        }
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  if (balanced_wr) {
    return(variance_balanced_wr_hits(pool, unit, draw, whole, frac, element))
  }
  extra <- hits > whole
  # A single extra hit in a pool has no other to compare with, so every hit
  # of that pool is read as a draw.
  extra_units <- tapply(unit[extra], pool[extra], function(u) length(unique(u)))
  every_hit <- pool %in% as.integer(names(extra_units)[extra_units == 1L])
  if (any(every_hit)) {
    unit <- group_ids(
      data.frame(lone = every_hit, id = ifelse(every_hit, draw, unit)),
      c("lone", "id")
    )
    hits[every_hit] <- 1L
    extra[every_hit] <- TRUE
  }
  list(
    unit = unit,
    hits = hits,
    whole = whole,
    frac = frac,
    extra = extra,
    every_hit = every_hit,
    element = element
  )
}

#' The extra hits of a balanced stage with replacement, hit by hit
#'
#' A unit is given the integer part of its expected hits deterministically,
#' and any number of hits beyond it. Each hit beyond the integer part is a
#' separate unit for the term of the stage, and the other hits do not enter
#' it. Which hits of a unit count as the extra ones does not matter where
#' nothing is sampled below the stage, since they contain the same rows. A
#' pool with one extra hit has no other to compare it with, and every hit
#' of it is read as a draw (`every_hit`).
#' @return As `variance_stage_hits()`.
#' @noRd
variance_balanced_wr_hits <- function(pool, unit, draw, whole, frac, element) {
  first <- !duplicated(draw)
  rank <- stats::ave(seq_len(sum(first)), unit[first], FUN = seq_along)
  extra <- (rank > whole[first])[match(draw, draw[first])]
  extra_hits <- tapply(draw[extra], pool[extra], function(d) length(unique(d)))
  every_hit <- pool %in% as.integer(names(extra_hits)[extra_hits == 1L])
  own <- extra | every_hit
  list(
    unit = group_ids(
      data.frame(own = own, id = ifelse(own, draw, unit)),
      c("own", "id")
    ),
    hits = rep(1L, length(draw)),
    whole = whole,
    frac = frac,
    extra = own,
    every_hit = every_hit,
    element = element
  )
}

#' The frame position of an element stage's rows, from the digest
#' @return A function of a data frame containing `.sample_id`, or NULL when the
#'   digest does not link the stage's rows.
#' @noRd
variance_hit_element <- function(x, i) {
  digest <- read_frame_digest(x)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(NULL)
  }
  stage <- Filter(function(s) identical(s$stage_id, i), digest$stages)
  selected <- if (length(stage)) stage[[1]]$selected
  if (is_null(selected) || is_null(selected$sample_row)) {
    return(NULL)
  }
  offset <- replicate_sample_id_offset(x)
  function(d) {
    if (is_null(d$.sample_id)) {
      return(NULL)
    }
    at <- match(d$.sample_id - offset, selected$sample_row)
    ifelse(
      is.na(at),
      NA_character_,
      paste(selected$pool_id[at], selected$unit_id[at])
    )
  }
}

#' Whether a stratified stage was drawn once over its strata, as the cube is
#' @noRd
variance_one_draw_over_strata <- function(draw_spec, entry) {
  length(entry$strata$user) > 0L &&
    (identical(draw_spec$method, "cube") ||
      isTRUE(draw_spec$method_supports_strata))
}

#' The named columns of the rows as a matrix, or the names that are missing
#' @noRd
variance_stage_columns <- function(df, vars) {
  if (is_null(vars)) {
    return(NULL)
  }
  missing <- setdiff(vars, names(df))
  usable <- length(missing) == 0L &&
    all(vapply(df[vars], is.numeric, logical(1)))
  list(
    values = if (usable) as.matrix(df[vars]),
    missing = if (usable) {
      character(0)
    } else if (length(missing)) {
      missing
    } else {
      vars
    }
  )
}

#' A key of the rows over some columns, the same on a sample and its frame
#' @noRd
variance_frame_key <- function(data, vars) {
  if (length(vars) == 0L) {
    return(rep("", nrow(data)))
  }
  do.call(paste, c(lapply(data[vars], as.character), sep = "\r"))
}

#' The columns that identify a stage's units, on the rows and on a frame
#'
#' The strata and the clusters of the stage and of the stages above it.
#' @noRd
variance_unit_vars <- function(design, stages, pos) {
  unique(unlist(lapply(stages[seq_len(pos)], function(j) {
    c(design$stages[[j]]$strata$vars, design$stages[[j]]$clusters$vars)
  })))
}

#' The balancing values of the units of a stage
#'
#' At an element stage they are read on the rows. A stage drawn on clusters
#' was balanced on the sum of each cluster over the frame, which the rows of
#' the sample do not contain, so they are read on the frame, and are absent
#' without it.
#' @return As `variance_stage_columns()`.
#' @noRd
variance_stage_aux <- function(df, design, stages, pos, frame) {
  stage <- design$stages[[stages[pos]]]
  vars <- stage$draw_spec$aux
  if (is_null(vars) || is_null(stage$clusters)) {
    return(variance_stage_columns(df, vars))
  }
  key_vars <- variance_unit_vars(design, stages, pos)
  if (
    is_null(frame) ||
      !all(c(key_vars, vars) %in% names(frame)) ||
      !all(key_vars %in% names(df)) ||
      !all(vapply(frame[vars], is.numeric, logical(1)))
  ) {
    return(list(values = NULL, missing = vars, clustered = TRUE))
  }
  sums <- rowsum(
    as.matrix(frame[vars]),
    variance_frame_key(frame, key_vars),
    reorder = FALSE
  )
  values <- sums[
    match(variance_frame_key(df, key_vars), rownames(sums)),
    ,
    drop = FALSE
  ]
  rownames(values) <- NULL
  if (anyNA(values)) {
    return(list(values = NULL, missing = vars, clustered = TRUE))
  }
  list(values = values, missing = character(0))
}

#' The columns of a balanced block: a size column per stratum, the
#' balancing variables over the probabilities, and the bound categories
#' @noRd
variance_balanced_columns <- function(stratum_key, prob, aux, bounds) {
  levels_seen <- unique(stratum_key)
  size <- outer(stratum_key, levels_seen, "==") + 0
  colnames(size) <- paste0("size:", levels_seen)
  if (!is_null(aux)) {
    aux <- aux / prob
    colnames(aux) <- paste0("aux:", colnames(aux))
  }
  cbind(size, aux, bounds)
}

#' The covariance of the balancing totals of a cube at the first stage
#'
#' The design is drawn again on the frame, and each redraw gives the HT
#' totals of the columns of `variance_balanced_columns()` over its units
#' not selected with certainty. The flight phase keeps those totals fixed, so
#' their covariance is what the landing phase adds.
#' @return A covariance matrix named by column.
#' @noRd
variance_landing_covariance <- function(
  x,
  df,
  design,
  stages,
  pos,
  frame,
  landing,
  call
) {
  refuse <- function(why) {
    abort_samplyr(
      c(
        "{.code balanced = \"landing\"} cannot be used for this sample.",
        "x" = why,
        "i" = "{.code balanced = \"deville_tille\"} requires no redraw."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  if (pos != 1L || stages[1L] != 1L) {
    refuse(
      "Its cube stage is not the first stage of the design, and only
      the first stage is drawn again from a frame."
    )
  }
  stage <- design$stages[[1L]]
  vars <- stage$draw_spec$aux
  bound_vars <- stage$draw_spec$bounds
  key_vars <- variance_unit_vars(design, stages, 1L)
  redraws <- tryCatch(
    suppressWarnings(suppressMessages(
      if (length(design$stages) > 1L) {
        execute(
          design,
          frame,
          stages = 1L,
          seed = landing$seed,
          reps = landing$draws,
          frame_digest = "none"
        )
      } else {
        execute(
          design,
          frame,
          seed = landing$seed,
          reps = landing$draws,
          frame_digest = "none"
        )
      }
    )),
    error = function(e) {
      refuse(paste0(
        "The design could not be drawn again on the frame: ",
        cli_literal(conditionMessage(e))
      ))
    }
  )
  d <- as.data.frame(redraws)
  if (!is_null(stage$clusters)) {
    # One row per cluster of each redraw. An element stage has one per unit.
    first <- !duplicated(data.frame(
      d$.replicate,
      variance_frame_key(d, key_vars)
    ))
    d <- d[first, , drop = FALSE]
  }
  weight <- d[[".weight_1"]] %||% d[[".weight"]]
  prob <- 1 / weight
  keep <- !is_certainty_probability(prob)
  d <- d[keep, , drop = FALSE]
  prob <- prob[keep]
  aux <- if (!is_null(vars)) {
    held <- variance_stage_aux(d, design, stages, 1L, frame)
    if (is_null(held$values)) {
      refuse(
        "The frame does not contain the balancing variables of its units."
      )
    }
    held$values
  }
  bounds <- if (!is_null(bound_vars)) {
    variance_stage_bounds(d, bound_vars)$values
  }
  columns <- variance_balanced_columns(
    variance_frame_key(d, stage$strata$vars),
    prob,
    aux,
    bounds
  )
  totals <- rowsum(columns, d$.replicate)
  stats::cov(totals)
}

#' The indicators of every category of a stage's bound variables
#'
#' A count bound keeps a category's count between the two integers around
#' its expected count, read in the variance form as a balancing
#' equation on the category's indicator times the probability.
#' @return As `variance_stage_columns()`, or NULL without bound variables.
#' @noRd
variance_stage_bounds <- function(df, vars) {
  if (is_null(vars)) {
    return(NULL)
  }
  missing <- setdiff(vars, names(df))
  if (length(missing) > 0L) {
    return(list(values = NULL, missing = missing))
  }
  blocks <- lapply(vars, function(var) {
    key <- as.character(df[[var]])
    levels_seen <- unique(key)
    block <- outer(key, levels_seen, "==") + 0
    colnames(block) <- paste0(var, "=", levels_seen)
    block
  })
  list(values = do.call(cbind, blocks), missing = character(0))
}

#' The values of the units of a balanced or spatial stage, with an error
#' when the rows of the sample no longer contain them
#' @noRd
variance_stage_values <- function(stage, what, rows, call) {
  held <- stage[[what]]
  role <- switch(
    what,
    aux = "balancing variables",
    bounds = "bound variables",
    "coordinates"
  )
  if (is_null(held)) {
    abort_variance_form(
      "No {role} is recorded for stage {stage$stage}.",
      call = call
    )
  }
  values <- held$values[rows, , drop = FALSE]
  if (is_null(held$values) || any(!is.finite(values))) {
    columns <- if (length(held$missing)) {
      held$missing
    } else {
      colnames(held$values)
    }
    if (isTRUE(held$clustered)) {
      abort_samplyr(
        c(
          "Stage {stage$stage} was balanced on the cluster sums of {.field
           {columns}} over the frame, which the rows of the sample do not
           contain.",
          "i" = "Give the frame the stage was drawn from as
                 {.field frame} in {.arg variance_options}, with the
                 clusters' columns and these variables."
        ),
        class = "samplyr_error_variance_columns_missing",
        call = call
      )
    }
    abort_samplyr(
      c(
        "The variance form of stage {stage$stage} requires its {role} in the
         rows of the sample, which no longer contain them as finite numbers.",
        "x" = "Columns: {.field {columns}}.",
        "i" = "Keep the columns used by the draw in the sample."
      ),
      class = "samplyr_error_variance_columns_missing",
      call = call
    )
  }
  values
}

#' @noRd
check_variance_input_prob <- function(prob, unit, wr, stage, call) {
  bad <- is_null(prob) ||
    any(!is.finite(prob)) ||
    any(prob <= 0) ||
    (!wr && any(prob > 1 + 100 * .Machine$double.eps))
  first <- !duplicated(unit)
  if (bad || any(prob != prob[first][match(unit, unit[first])])) {
    abort_variance_form(
      "The probabilities recorded for the units of stage {stage} are not valid.",
      call = call
    )
  }
}

## A form assembled from the input

#' The structured form of a variance input, for the kernels built so far
#'
#' One term per stage, over the stage's active units, with one block per
#' pool scaled by the pool's multiplier. Each pool's kernel follows the
#' stage's method (`variance_stage_kernel()`).
#' @noRd
build_variance_form <- function(
  input,
  psd = "no_projection",
  systematic = "approximate",
  balanced = "approximate",
  neighbors = 3L,
  minimum_replacement = "approximate",
  two_phase = FALSE,
  call = rlang::caller_env()
) {
  terms <- list()
  for (s in input$stages) {
    act <- s$active
    if (!any(act)) {
      next
    }
    ids <- unique(s$unit[act])
    unit <- match(s$unit, ids)
    unit[!act] <- NA_integer_
    first <- match(ids, s$unit)
    family <- variance_stage_family(
      s,
      call,
      balanced = balanced,
      minimum_replacement = minimum_replacement,
      two_phase = two_phase
    )
    if (
      identical(balanced, "landing") &&
        identical(family, "deville_tille") &&
        is_null(s$landing)
    ) {
      abort_samplyr(
        c(
          "{.code balanced = \"landing\"} cannot be used for stage
           {s$stage}, drawn with {.val {s$method}}.",
          "x" = "The landing variance is computed from redraws of a
                 {.val cube} at the first stage of a single-phase sample.",
          "i" = "{.code balanced = \"deville_tille\"} requires no redraw."
        ),
        class = "samplyr_error_variance_method_unsupported",
        call = call
      )
    }
    # A balanced draw made once over the strata of a parent is one block.
    unit_pool <- if (identical(family, "deville_tille")) {
      s$block[first]
    } else {
      s$pool[first]
    }
    pools <- unique(unit_pool)
    members <- lapply(pools, function(p) which(unit_pool == p))
    collapsed <- vapply(
      members,
      function(m) {
        flags <- unique(s$collapsed[first[m]] %||% FALSE)
        if (length(flags) != 1L) {
          abort_variance_form(
            "A pool mixes units read with and without replacement.",
            call = call
          )
        }
        flags
      },
      logical(1)
    )
    sd_form <- if (!all(collapsed)) {
      variance_systematic_form(s, systematic, call)
    }
    if (!is_null(sd_form)) {
      # Successive differences run in the sampler's order.
      members[!collapsed] <- lapply(members[!collapsed], function(m) {
        m[order(s$order$position[s$unit[first[m]]])]
      })
    }
    blocks <- lapply(seq_along(members), function(b) {
      m <- members[[b]]
      where <- paste0("stage ", s$stage, ", pool ", b)
      block <- variance_stage_kernel(
        s,
        s$unit[first[m]],
        s$prob[first[m]],
        where,
        psd,
        call,
        sd_form = if (!collapsed[[b]]) sd_form,
        family = family,
        rows = first[m],
        neighbors = neighbors,
        collapsed = collapsed[[b]]
      )
      multiplier <- unique(s$multiplier[first[m]])
      if (length(multiplier) != 1L) {
        abort_variance_form(
          "A pool's units differ in their multiplier.",
          call = call
        )
      }
      variance_block_scale(block, multiplier)
    })
    terms[[length(terms) + 1L]] <- variance_term(
      unit,
      blocks,
      members,
      n_units = length(ids),
      call = call
    )
  }
  variance_form(terms, nrow(input$rows), call = call)
}

#' Methods whose kernel reads the sampled units' joint probabilities
#' @noRd
variance_joint_methods <- c("pps_cps", "pps_sampford")

#' The stage's joint inclusion probabilities, indexed by its units
#'
#' `joint_expectation()` gives one matrix per stage over the units of the
#' stage in order of first appearance among its rows, which contain fewer
#' zero rows than those of the variance input. Units are matched by the
#' values that identify them, and the matrix diagonal must equal the
#' recorded probability of each unit.
#' @return A list with the matrix, `index`, the matrix row of each of the
#'   input's units at this stage, and for a Brewer stage `exact`, whether
#'   each unit's row is exact.
#' @noRd
variance_stage_joint <- function(
  x,
  df,
  design,
  stages,
  pos,
  unit,
  prob,
  call,
  element = NULL
) {
  i <- stages[pos]
  local_joint_exact_flags()
  matrix <- tryCatch(
    joint_expectation(x, stages = i)[[i]],
    samplyr_error_digest_summarized = function(e) {
      hits <- identical(e$chance_kind, "expected_hits")
      joint <- if (hits) "joint expected hits" else "joint probabilities"
      values <- if (hits) "expected hits" else "inclusion probabilities"
      value <- if (hits) "expected number of hits" else "inclusion probability"
      abort_samplyr(
        c(
          "Stage {i}'s {joint} cannot be computed from this sample's record.",
          "x" = "The frame digest records only a summary of the {values} of
                 the stage, and the {joint} of {.val
                 {design$stages[[i]]$draw_spec$method}} are computed from the
                 {value} of every unit.",
          "i" = "Execute the design with {.code frame_digest = \"full\"} to
                 record them."
        ),
        class = "samplyr_error_variance_joint_unavailable",
        parent = e,
        call = call
      )
    }
  )
  rows <- stage_unit_rows(
    export_rows(x, design, stages, notify = FALSE, call = call),
    i
  )
  own_key <- variance_unit_key(df, design, stages, pos, element)
  joint_key <- unique(variance_unit_key(rows, design, stages, pos, element))
  first <- !duplicated(unit)
  index <- rep(NA_integer_, max(unit))
  index[unit[first]] <- match(own_key[first], joint_key)
  # Placeholders below their record's stage have no unit in the matrix.
  real <- unit[first][!is.na(index[unit[first]])]
  # Guard against units matched to the wrong rows, a gap of the order of the
  # probabilities, not the 1e-9 drift an exact joint matrix's diagonal has.
  if (
    is_null(matrix) ||
      nrow(matrix) != length(joint_key) ||
      !isTRUE(all.equal(
        diag(matrix)[index[real]],
        prob[first][match(real, unit[first])],
        tolerance = 1e-8
      ))
  ) {
    abort_variance_form(
      "The joint probabilities of stage {i} do not match its units.",
      call = call
    )
  }
  flags <- attr(matrix, "exact")
  exact <- if (!is_null(flags)) {
    out <- rep(FALSE, max(unit))
    out[real] <- flags[index[real]]
    out
  }
  attr(matrix, "exact") <- NULL
  list(matrix = matrix, index = index, exact = exact)
}

#' The joint probabilities of a Brewer stage, where the record has them
#'
#' Brewer's method has exact joint probabilities for two draws in a pool,
#' and sondage enumerates them on a pool that is small enough
#' (`brewer_joint_is_exact()`). Sen-Yates-Grundy uses them there, and a
#' larger pool keeps Brewer's approximation, so the warning about its
#' approximate matrix is not raised here. They require the inclusion
#' probability of every unit, so a sample whose record does not give them,
#' as when its digest summarized them, keeps Brewer's approximation, and NULL
#' is returned. Any error on the joint probabilities falls back the same way,
#' since the approximation requires none, unless they are `required`, and the
#' error is then raised.
#' @noRd
variance_brewer_joint <- function(
  x,
  df,
  design,
  stages,
  pos,
  unit,
  prob,
  call,
  required = FALSE
) {
  fetch <- function() {
    withCallingHandlers(
      variance_stage_joint(x, df, design, stages, pos, unit, prob, call),
      samplyr_warning_joint_approximation = function(w) {
        invokeRestart("muffleWarning")
      }
    )
  }
  if (required) {
    return(fetch())
  }
  tryCatch(fetch(), error = function(e) NULL)
}

#' Each unit's position in the sampler's order at a systematic stage
#'
#' The frame digest records it as `selected$unit_id`, unique within each of
#' its pools, linked to the sample's rows by `sample_row`, the `.sample_id`
#' of the row, at an element stage and by the unit's key at a clustered one.
#' The key is rebuilt on the rows of the input with the function of the
#' digest. Units placed nowhere, placed twice, or sharing a position within
#' a digest pool make the order unknown. A variance stratum that merges
#' design strata contains several digest pools. The placeholder row of an
#' empty parent (`real` FALSE) is not placed and keeps the order known.
#' @return A list with `position`, per unit id (NA where unknown), and
#'   `status`: "ok", "no_digest", "untraced" (a digest with no record of
#'   the selection of the stage) or "unmatched".
#' @noRd
variance_stage_order <- function(
  x,
  df,
  design,
  stages,
  pos,
  unit,
  real = rep(TRUE, nrow(df))
) {
  i <- stages[pos]
  digest <- read_frame_digest(x)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(list(position = NULL, status = "no_digest"))
  }
  stage <- Filter(function(s) identical(s$stage_id, i), digest$stages)
  selected <- if (length(stage)) stage[[1]]$selected
  if (is_null(selected) || nrow(selected) == 0L) {
    return(list(position = NULL, status = "untraced"))
  }
  cluster_vars <- design$stages[[i]]$clusters$vars
  at <- if (is_null(cluster_vars)) {
    # The sample's row identity, which a reordering of its rows keeps.
    if (is_null(selected$sample_row) || is_null(df$.sample_id)) {
      return(list(position = NULL, status = "unmatched"))
    }
    ids <- df$.sample_id - replicate_sample_id_offset(x)
    match(ids, selected$sample_row)
  } else {
    key_vars <- c(
      intersect(collect_ancestor_cluster_vars(design, i), names(df)),
      cluster_vars
    )
    if (is_null(selected$key) || !all(key_vars %in% names(df))) {
      return(list(position = NULL, status = "unmatched"))
    }
    keys <- digest_path_keys(df, seq_len(nrow(df)), key_vars)
    own <- selected$key
    if (anyDuplicated(own)) {
      # Hits of one parent unit share keys; the digest names the hit.
      occ <- stage[[1]]$pools$parent_occurrence
      draw <- variance_parent_draw(df, i)
      if (is_null(occ) || is_null(draw)) {
        return(list(position = NULL, status = "unmatched"))
      }
      own <- paste(own, occ[match(selected$pool_id, stage[[1]]$pools$pool_id)])
      keys <- paste(keys, df[[draw]])
    }
    if (anyDuplicated(own)) {
      # Pools under hits of two earlier stages share keys and the last hit.
      variance_match_hit_pools(df, design, i, keys, own, selected$pool_id, real)
    } else {
      match(keys, own)
    }
  }
  row_position <- selected$unit_id[at]
  first <- !duplicated(unit)
  position <- rep(NA_integer_, max(unit))
  position[unit[first]] <- as.integer(row_position[first])
  # A unit's rows must agree, and units of one digest pool must not share one.
  agrees <- tapply(row_position, unit, function(p) length(unique(p)) == 1L)
  placed <- !is.na(position[unit[first]])
  clash <- anyDuplicated(
    paste(selected$pool_id[at][first], position[unit[first]])[placed]
  ) >
    0L
  # The placeholder of an empty parent is no unit the stage selected.
  if (!all(agrees) || clash || !all(placed[real[first]])) {
    return(list(position = NULL, status = "unmatched"))
  }
  list(position = position, status = "ok")
}

#' The digest unit of each row where digest pools share their qualified keys
#'
#' The sample's rows are grouped by their ancestors, the hits of every earlier
#' stage and the stage's strata, and each group is matched to a digest pool in
#' which the same units were selected. Pools in which the same units of one
#' parent unit were selected have them in the same order, so any of them can be
#' used.
#' @return Rows of the `selected` table of the digest, NA where no pool
#'   contains the units of the group and on the placeholder rows of empty
#'   parents.
#' @noRd
variance_match_hit_pools <- function(df, design, i, keys, own, pool_id, real) {
  vars <- intersect(
    c(
      collect_ancestor_cluster_vars(design, i),
      draw_columns(seq_len(i - 1L)),
      design$stages[[i]]$strata$vars
    ),
    names(df)
  )
  group <- group_ids(df, vars)
  signature <- function(key, by) {
    vapply(
      split(key, by),
      function(k) paste(sort(unique(k)), collapse = "\r"),
      ""
    )
  }
  have <- signature(own, pool_id)
  want <- signature(keys[real], group[real])
  # The k-th group with a set of units matches the k-th pool that selected it.
  nth <- function(x) stats::ave(seq_along(x), x, FUN = seq_along)
  pool_of <- names(have)[match(
    paste(want, nth(want)),
    paste(have, nth(have))
  )]
  row_pool <- pool_of[match(group, as.integer(names(want)))]
  at <- match(paste(row_pool, keys), paste(pool_id, own))
  at[!real] <- NA_integer_
  at
}

#' The hit column a stage's digest pools are qualified by, or NULL
#'
#' The digest names a pool's parent hit by the value of the latest earlier
#' `.draw_k` column.
#' @noRd
variance_parent_draw <- function(df, i) {
  draws <- stage_columns(names(df), "draw")
  k <- stage_column_stage(draws, "draw")
  draws <- draws[k < i]
  if (length(draws) == 0L) {
    return(NULL)
  }
  draws[which.max(k[k < i])]
}

#' Values identifying each row's stage unit: strata and clusters of every
#' stage down to this one with the hits of earlier stages, and the sample
#' row for an element stage, or what `element` gives where a unit has
#' several rows
#' @noRd
variance_unit_key <- function(df, design, stages, pos, element = NULL) {
  vars <- unlist(lapply(stages[seq_len(pos)], function(k) {
    spec <- design$stages[[k]]
    c(spec$strata$vars, spec$clusters$vars)
  }))
  draws <- intersect(draw_columns(stages[seq_len(pos - 1L)]), names(df))
  parts <- as.list(df[unique(c(vars, draws))])
  if (is_null(design$stages[[stages[pos]]]$clusters)) {
    parts$.sample_id <- if (is_null(element)) df$.sample_id else element(df)
  }
  do.call(paste, c(lapply(parts, as.character), sep = "\r"))
}

#' The kernel of one pool of a stage
#'
#' A registered method follows its declared variance family. Built-in
#' methods follow the routing of the M1 design: exact SYG for CPS and
#' Sampford, Brewer's approximation for the other fixed-size unequal
#' probability methods, SRS for equal probabilities, with replacement for
#' SRSWR and multinomial PPS, Poisson for the random-size methods.
#' @param units The stage's units of this pool.
#' @noRd
variance_stage_kernel <- function(
  stage,
  units,
  prob,
  where,
  psd,
  call,
  sd_form = NULL,
  family = variance_stage_family(stage, call),
  rows = NULL,
  neighbors = 3L,
  collapsed = FALSE
) {
  n <- length(prob)
  if (identical(family, "poisson")) {
    return(variance_kernel_poisson(prob))
  }
  if (collapsed && n >= 2L) {
    return(variance_kernel_wr(n))
  }
  # A block over several strata requires two units in each of them.
  strata <- if (identical(family, "deville_tille")) stage$pool[rows]
  if (
    n < 2L || (!is_null(strata) && any(tabulate(match(strata, strata)) == 1L))
  ) {
    abort_samplyr(
      c(
        "Stage {stage$stage} has a stratum with one sampled unit that was not selected with certainty.",
        "i" = "Its variance cannot be estimated from one unit. {.code
               stratify_by(variance_strata = )} collapses such strata, and the
               same seed selects the same units again."
      ),
      class = "samplyr_error_variance_singleton",
      call = call
    )
  }
  if (!is_null(sd_form)) {
    return(variance_kernel_sd_pik(prob, sd_form))
  }
  if (!is_null(stage$pmr) && stage$pmr$every_hit[rows[1L]]) {
    return(variance_kernel_wr(n))
  }
  # A Brewer pool whose joint probabilities are exact uses them. A stage of
  # the Brewer family has a joint matrix only for that method.
  if (
    identical(family, "brewer") &&
      !is_null(stage$joint$exact) &&
      all(stage$joint$exact[units] %in% TRUE)
  ) {
    family <- "syg"
  }
  switch(
    family,
    srs = variance_kernel_srswor(n, prob[1L]),
    wr = variance_kernel_wr(n),
    bwr_wr = variance_kernel_wr(n),
    bwr_resid = {
      aux <- if (!is_null(stage$aux)) {
        variance_stage_values(stage, "aux", rows, call)
      }
      # One size column, then the balancing variables over the expected
      # hits, one row per extra hit.
      variance_kernel_wr_residual(
        variance_balanced_columns(stage$stratum_key[rows], prob, aux, NULL),
        where,
        call = call
      )
    },
    brewer = variance_kernel_brewer(prob),
    pmr_wr = variance_kernel_pmr_wr(stage$pmr$hits[rows]),
    pmr_brewer = variance_kernel_pmr_brewer(
      stage$pmr$frac[rows],
      stage$pmr$hits[rows],
      where,
      psd = psd,
      call = call
    ),
    pmr_syg = {
      idx <- stage$joint$index[units]
      variance_kernel_pmr_syg(
        stage$pmr$frac[rows],
        stage$pmr$whole[rows],
        stage$pmr$hits[rows],
        stage$joint$matrix[idx, idx, drop = FALSE],
        where,
        psd = psd,
        call = call
      )
    },
    deville_tille = {
      aux <- if (!is_null(stage$aux)) {
        variance_stage_values(stage, "aux", rows, call)
      }
      # A bound category's balancing variable is its indicator times the
      # probability, so its column is the indicator.
      bounds <- if (!is_null(stage$bounds)) {
        variance_stage_values(stage, "bounds", rows, call)
      }
      # One size column per stratum of the block, then the balancing
      # variables over the probabilities.
      columns <- variance_balanced_columns(
        stage$stratum_key[rows],
        prob,
        aux,
        bounds
      )
      landing <- if (!is_null(stage$landing)) {
        # A column the redraws never met has no variance among them.
        v <- matrix(0, ncol(columns), ncol(columns))
        at <- match(colnames(columns), colnames(stage$landing))
        v[!is.na(at), !is.na(at)] <- stage$landing[
          at[!is.na(at)],
          at[!is.na(at)]
        ]
        v
      }
      variance_kernel_deville_tille(
        prob,
        columns,
        where,
        landing = landing,
        call = call
      )
    },
    local_mean = {
      spread <- variance_stage_values(stage, "spread", rows, call)
      found <- sondage::spread_neighbors(
        spread,
        seq_len(n),
        k = min(neighbors, n - 1L)
      )
      variance_kernel_local_mean(found$unit, found$neighbor, n, call = call)
    },
    syg = {
      idx <- stage$joint$index[units]
      variance_kernel_syg(
        prob,
        stage$joint$matrix[idx, idx, drop = FALSE],
        where,
        psd = psd
      )
    }
  )
}

#' The successive-difference form of a systematic stage, or NULL
#'
#' NULL for a stage that is not systematic or keeps the current
#' approximation. A successive-difference form requires the order of the
#' sampler, so a stage whose order the record does not give is rejected.
#' @noRd
variance_systematic_form <- function(stage, systematic, call) {
  if (!isTRUE(stage$systematic_draw) || identical(systematic, "approximate")) {
    return(NULL)
  }
  if (!is_null(stage$pmr)) {
    abort_samplyr(
      c(
        "Successive differences are not available for stage {stage$stage},
         drawn with minimum replacement.",
        "i" = "Use {.code systematic = \"approximate\"}."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  if (!identical(stage$order$status, "ok")) {
    abort_samplyr(
      c(
        "The successive differences of stage {stage$stage} require the order of
         the draw, which this sample does not record.",
        "x" = switch(
          stage$order$status,
          no_digest = "The sample has no frame digest.",
          untraced = "The frame digest has no record of the selection at this
                      stage.",
          "The frame digest's positions do not match the sample's units."
        ),
        "i" = switch(
          stage$order$status,
          no_digest = "Execute with the default {.code frame_digest =
                       \"summary\"}. A replicated execution records none by
                       default, and a second phase drawn within the pools of
                       the first phase is treated as one phase without a
                       separate digest.",
          untraced = "A replicated execution has no record of its selections,
                      for any value of {.arg frame_digest}."
        ),
        "i" = "{.code systematic = \"approximate\"} requires no order."
      ),
      class = "samplyr_error_variance_sort_unavailable",
      call = call
    )
  }
  systematic
}

#' The variance family of a stage, or an error for a stage with no kernel yet
#'
#' @param two_phase Whether the stage is part of a two-phase export, for
#'   which `type = "subbootstrap"` is not available.
#' @noRd
variance_stage_family <- function(
  stage,
  call,
  balanced = "approximate",
  minimum_replacement = "approximate",
  two_phase = FALSE
) {
  method <- stage$method
  declared <- stage$variance_family
  # The extra hits of a balanced stage with replacement: read as draws
  # with replacement, or their residuals on the balancing variables.
  if (isTRUE(stage$balanced_wr)) {
    if (identical(balanced, "landing")) {
      abort_samplyr(
        c(
          "{.code balanced = \"landing\"} cannot be used for stage
           {stage$stage}, drawn with {.val {method}}.",
          "x" = "The landing variance is computed from redraws of a
                 {.val cube} at the first stage of a single-phase sample.",
          "i" = "{.code balanced = \"deville_tille\"} requires no redraw."
        ),
        class = "samplyr_error_variance_method_unsupported",
        call = call
      )
    }
    return(if (identical(balanced, "deville_tille")) "bwr_resid" else "bwr_wr")
  }
  # The exact form requires a positive joint probability for each pair of
  # extra hits, as for Chromy, unlike a systematic walk or a registered method.
  pmr_family <- if (identical(minimum_replacement, "approximate")) {
    "pmr_wr"
  } else if (identical(minimum_replacement, "brewer")) {
    "pmr_brewer"
  } else if (identical(method, "pps_chromy")) {
    "pmr_syg"
  }
  balanced_family <- if (balanced %in% c("deville_tille", "landing")) {
    "deville_tille"
  } else {
    "brewer"
  }
  spatial_family <- "local_mean"
  # A stage both balanced and spread has no form here, regardless of family.
  family <- if (isTRUE(stage$balanced_and_spread)) {
    NULL
  } else if (!is_null(declared)) {
    switch(
      declared,
      srs = "srs",
      pps_brewer = "brewer",
      poisson = "poisson",
      wr = "wr",
      balanced = balanced_family,
      systematic = "brewer",
      spatial = spatial_family,
      pmr = pmr_family,
      NULL
    )
  } else if (method %in% pmr_methods) {
    pmr_family
  } else if (method %in% spatial_balanced_methods) {
    spatial_family
  } else if (method %in% rs_poisson_methods) {
    "poisson"
  } else if (method %in% c("srswor", "systematic")) {
    "srs"
  } else if (method %in% wr_methods) {
    "wr"
  } else if (method %in% variance_joint_methods) {
    "syg"
  } else if (identical(method, "cube")) {
    balanced_family
  } else if (
    method %in% c("pps_brewer", "pps_sps", "pps_pareto", "pps_systematic")
  ) {
    "brewer"
  }
  if (is_null(family)) {
    reason <- if (identical(method, "pps_systematic_mr")) {
      "A systematic walk never selects some pairs of units together, so the
       exact form of {.code minimum_replacement = \"syg\"} does not exist
       for it."
    } else if (identical(declared, "pmr") || method %in% pmr_methods) {
      "The exact form of {.code minimum_replacement = \"syg\"} requires a
       positive probability that every pair of units has an extra hit together.
       A registered method declares no such probabilities, so the form is
       available for {.val pps_chromy} only."
    } else if (isTRUE(stage$balanced_and_spread)) {
      "No variance form is available for a sample that is both balanced and
       spatially spread."
    } else if (!is_null(declared)) {
      "Its registration declares no variance family that these replicates
       support."
    } else {
      "No variance form is available for it."
    }
    hint <- if (identical(declared, "pmr") || method %in% pmr_methods) {
      "{.code minimum_replacement = \"approximate\"} and {.code \"brewer\"}
       require no joint probabilities."
    } else if (two_phase) {
      "For a variance, the phase-1 units can be treated as drawn with
       replacement, in an ultimate-cluster design. See {.help as_svydesign}."
    } else {
      "{.code type = \"subbootstrap\"} gives a generic bootstrap for this
       stage."
    }
    abort_samplyr(
      c(
        "Generalized replicates cannot represent stage {stage$stage}, drawn
         with {.val {method}}.",
        "x" = reason,
        "i" = hint
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  family
}

#' A later random-size stage whose empty pools execution did not record
#'
#' A selected unit whose pools all drew nothing has no row, and without the
#' record it cannot be told from a unit never selected.
#' @noRd
empty_pools_unrecorded <- function(x, later_random_size) {
  isTRUE(later_random_size) && is_null(attr(x, "metadata")$empty_pools)
}

#' Stop with an error when a later random-size stage may have left selected
#' units without a row and without a record
#' @noRd
check_empty_pools_recorded <- function(
  x,
  later_random_size,
  call = caller_env()
) {
  if (!empty_pools_unrecorded(x, later_random_size)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "This sample does not record the pools left empty at its later
       random-size stages.",
      "i" = "A selected unit whose pools are all empty has no row, and
             without that record it cannot be distinguished from a unit not
             selected. Use the sample returned by {.fn execute}."
    ),
    class = "samplyr_error_variance_missing_parents",
    call = call
  )
}

#' Selected units of a stage that have no row, by the frame digest
#'
#' The digest, when kept, only checks that every selected unit is here. A
#' zero row is a selected unit down to its record's stage.
#' @noRd
selected_units_missing <- function(digest, stage, unit, zero_from) {
  stage_digest <- Filter(
    function(s) identical(s$stage_id, stage),
    digest$stages
  )
  selected <- is.na(zero_from) | zero_from > stage
  length(stage_digest) > 0L &&
    length(unique(unit[selected])) != sum(stage_digest[[1]]$pools$n_realized)
}
