## What a variance form reads from an executed sample

#' The variance input of an executed sample
#'
#' One description of the sample's analysis rows, stage by stage, for the
#' structured variance forms. The rows are those of `export_rows()` with
#' every level kept, so a selected unit with nothing below it stays in its
#' pool as a zero row of weight 0.
#'
#' Per stage:
#' - `pool`: the stratum within the parent unit, a partition of the rows.
#' - `unit`: the stage's sampling unit, numbered across pools. For a stage
#'   drawn with replacement it is the draw occurrence.
#' - `first_order`: `"inclusion"` when `prob` holds inclusion probabilities,
#'   `"expected_hits"` when it holds the expected hits of one draw.
#' - `certain`: the unit was taken with certainty, so it has no term of its
#'   own at this stage and its lower stages keep their multiplier.
#' - `multiplier`: the product of the upper stages' probabilities, the
#'   factor of this stage's term on the weighted-value scale (Sarndal,
#'   Swensson and Wretman 1992, Result 4.3.1). It is zero below a stage
#'   drawn with replacement, whose term already holds the lower stages.
#' - `active`: the rows whose unit enters this stage's term.
#' - `block`: the units one kernel block holds, the pool, or the parent unit
#'   for a balanced draw made once over the parent's strata.
#' - `aux`, `spread`: the balancing values and the coordinates of a balanced
#'   or spatial stage, one row per analysis row, with `missing` naming the
#'   columns the sample's rows no longer hold.
#' - `pmr`: for a minimum-replacement stage, each row's hits, the whole and
#'   fractional parts of its expected hits, and whether its unit holds the
#'   extra hit (`variance_stage_hits()`). The stage's `unit` is then the
#'   sampled unit, which holds its hits, and the stages below keep one
#'   parent per hit.
#' @param minimum_replacement The form a minimum-replacement stage takes,
#'   which decides the factor it passes to the stages below.
#' @param pps_brewer Whether a Brewer stage's joint probabilities are read
#'   for its pools of two draws: where the record gives them (`"auto"`),
#'   never (`"approximate"`), or as a requirement (`"syg"`).
#' @return A `samplyr_variance_input` with `rows`, `weight`, `zero_from` and
#'   `stages`.
#' @noRd
build_variance_input <- function(x, minimum_replacement = "approximate",
                                 pps_brewer = "auto",
                                 call = rlang::caller_env()) {
  if (!is_null(attr(x, "metadata")$prev_phase)) {
    abort_variance_form("The variance input does not describe two phases yet.",
      call = call)
  }
  design <- get_design(x)
  stages <- get_stages_executed(x)
  df <- export_rows(x, design, stages, every_level = TRUE, call = call)
  zero_from <- attr(df, "zero_from")
  spec <- export_stage_spec(df, design, stages)
  midstage <- Filter(function(e) e$midstage_element, spec$stage)
  if (length(midstage) > 0L) {
    abort_survey_midstage_element(midstage[[1]]$stage, call = call)
  }
  kinds <- vapply(spec$stage, function(e) e$kind, character(1))
  if (empty_pools_unrecorded(x, any(kinds[-1L] == "rs_poisson"))) {
    abort_samplyr(
      c(
        "This sample does not record the pools its later random-size stages
         left empty.",
        "i" = "A selected unit whose pools all drew nothing has no row, and
               without that record it cannot be told from a unit never
               selected. Use the sample {.fn execute} returned."
      ),
      class = "samplyr_error_variance_missing_parents",
      call = call
    )
  }
  digest <- get_frame_digest(x)
  multiplier <- rep(1, nrow(df))
  parent <- rep(1L, nrow(df))
  entries <- vector("list", length(stages))
  for (pos in seq_along(stages)) {
    i <- stages[pos]
    entry <- spec$stage[[pos]]
    # User strata only, since certainty units leave through `certain`.
    strata <- if (length(entry$strata$user)) {
      group_ids(df, entry$strata$user)
    } else {
      rep(1L, nrow(df))
    }
    pool <- group_ids(data.frame(parent = parent, stratum = strata),
      c("parent", "stratum"))
    unit <- group_ids(data.frame(pool = pool, unit = entry$unit$id),
      c("pool", "unit"))
    if (pos < length(stages) &&
        selected_units_missing(digest, i, unit, zero_from)) {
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
      flag <- df[[paste0(".certainty_", i)]]
      if (is_null(flag)) rep(FALSE, nrow(df)) else flag %in% TRUE
    } else {
      is_certainty_probability(prob)
    }
    check_variance_input_prob(prob, unit, wr, i, call)
    draw_spec <- design$stages[[i]]$draw_spec
    pmr <- if (wr && is_pmr_draw(draw_spec)) {
      variance_stage_hits(x, df, design, i, pool, unit, prob, call)
    }
    # A minimum-replacement term is over the sampled units, each holding its
    # hits, and only a unit with the extra hit enters it.
    term_unit <- if (is_null(pmr)) unit else pmr$unit
    active <- !certain & multiplier > 0 &
      (if (is_null(pmr)) TRUE else pmr$extra)
    exact_pmr <- !is_null(pmr) && any(active & !pmr$every_hit) &&
      identical(minimum_replacement, "syg") &&
      !identical(entry$method, "pps_systematic_mr")
    entries[[pos]] <- list(
      stage = i,
      method = entry$method,
      kind = entry$kind,
      variance_family = draw_spec$method_variance,
      balanced_and_spread = !is_null(draw_spec$aux) &&
        !is_null(draw_spec$spread),
      systematic = entry$systematic,
      first_order = if (wr) "expected_hits" else "inclusion",
      pool = pool,
      unit = term_unit,
      prob = prob,
      certain = certain,
      multiplier = multiplier,
      active = active,
      pmr = pmr,
      block = if (variance_one_draw_over_strata(draw_spec, entry)) {
        parent
      } else {
        pool
      },
      aux = variance_stage_columns(df, draw_spec$aux),
      bounds = variance_stage_bounds(df, draw_spec$bounds),
      spread = variance_stage_columns(df, draw_spec$spread),
      joint = if (entry$method %in% variance_joint_methods) {
        variance_stage_joint(x, df, design, stages, pos, unit, prob, call)
      } else if (identical(entry$method, "pps_brewer") &&
                 !identical(pps_brewer, "approximate") &&
                 any(tabulate(pool[active & !duplicated(unit)]) == 2L)) {
        variance_brewer_joint(x, df, design, stages, pos, unit, prob, call,
          required = identical(pps_brewer, "syg"))
      } else if (exact_pmr) {
        # The diagonal holds E(K^2) = a^2 + (2 a + 1) f.
        variance_stage_joint(x, df, design, stages, pos, term_unit,
          pmr$whole^2 + (2 * pmr$whole + 1) * pmr$frac, call,
          element = pmr$element)
      },
      systematic_draw = is_systematic_draw(draw_spec),
      order = if (is_systematic_draw(draw_spec)) {
        variance_stage_order(x, df, design, stages, pos, unit, pool)
      }
    )
    # A unit taken with certainty passes its multiplier down unchanged, and
    # one drawn with replacement passes zero.
    multiplier <- multiplier * if (!is_null(pmr)) {
      ifelse(certain, 1, ifelse(pmr$every_hit, 0,
        variance_pmr_multiplier(pmr$hits, pmr$whole, pmr$frac,
          minimum_replacement)))
    } else if (wr) {
      as.numeric(certain)
    } else {
      prob
    }
    parent <- unit
  }
  structure(
    list(rows = df, weight = df$.weight, zero_from = zero_from,
         stages = entries),
    class = "samplyr_variance_input"
  )
}

#' Whether a stage's hits are the whole part of the expected hits or one more
#' @noRd
is_pmr_draw <- function(draw_spec) {
  draw_spec$method %in% pmr_methods ||
    identical(draw_spec$method_variance, "pmr")
}

#' The hits of a minimum-replacement stage, unit by unit
#'
#' Each hit is a row group of its own (`draw`), and the hits of one sampled
#' unit share the unit. A clustered stage names the unit by its cluster. An
#' element stage has no such name, so the unit is the frame position the
#' digest records for the row, needed only when a unit can be hit twice.
#'
#' A pool where a single unit holds an extra hit has no other extra hit to
#' compare it with. Every hit of such a pool is read as a draw
#' (`every_hit`), each a unit of its own with one hit.
#' @return A list of per-row vectors: `unit` (the sampled unit, numbered
#'   across pools), `hits`, `whole`, `frac`, `extra`, `every_hit`, and
#'   `element`, a function giving the element identity of a data frame's
#'   rows, or NULL for a clustered stage.
#' @noRd
variance_stage_hits <- function(x, df, design, i, pool, draw, prob, call) {
  tol <- 1e-9
  whole <- floor(prob + tol)
  frac <- pmax(prob - whole, 0)
  frac[frac < tol] <- 0
  cluster_vars <- design$stages[[i]]$clusters$vars
  element <- NULL
  unit <- if (!is_null(cluster_vars)) {
    group_ids(data.frame(pool = pool, df[cluster_vars]),
      c("pool", cluster_vars))
  } else if (all(whole == 0)) {
    draw
  } else {
    element <- variance_hit_element(x, i)
    position <- if (!is_null(element)) element(df)
    if (is_null(position) || anyNA(position)) {
      abort_samplyr(
        c(
          "Stage {i}'s repeated hits cannot be traced to their units.",
          "x" = "The sample's rows are not linked to a frame digest, which
                 tells two hits of one unit from two units.",
          "i" = "Use the sample {.fn execute} returned, with a frame
                 digest."
        ),
        class = "samplyr_error_variance_hits_untraced",
        call = call
      )
    }
    group_ids(data.frame(pool = pool, position = position),
      c("pool", "position"))
  }
  hits <- as.integer(table(unit[!duplicated(draw)])[as.character(unit)])
  if (any(hits < whole | hits > whole + (frac > 0))) {
    abort_samplyr(
      c(
        "Stage {i}'s hits are not the whole part of each unit's expected
         hits or one more.",
        "i" = "{.code type = \"subbootstrap\"} gives a generic bootstrap
               for this stage."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  extra <- hits > whole
  # One extra hit in a pool leaves nothing to compare it with, so every hit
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
  list(unit = unit, hits = hits, whole = whole, frac = frac, extra = extra,
       every_hit = every_hit, element = element)
}

#' The frame position of an element stage's rows, from the digest
#' @return A function of a data frame holding `.sample_id`, or NULL when the
#'   digest does not link the stage's rows.
#' @noRd
variance_hit_element <- function(x, i) {
  digest <- get_frame_digest(x)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(NULL)
  }
  stage <- Filter(function(s) identical(s$stage_id, i), digest$stages)
  selected <- if (length(stage)) stage[[1]]$selected
  if (is_null(selected) || is_null(selected$sample_row)) {
    return(NULL)
  }
  function(d) {
    if (is_null(d$.sample_id)) {
      return(NULL)
    }
    at <- match(d$.sample_id, selected$sample_row)
    paste(selected$pool_id[at], selected$unit_id[at])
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
    missing = if (usable) character(0) else if (length(missing)) missing else vars
  )
}

#' The indicators of every category of a stage's bound variables
#'
#' A count bound keeps a category's count between the two integers around
#' its expected count, which the variance form reads as a balancing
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

#' The values of a balanced or spatial stage's units, refused when the
#' sample's rows no longer hold them
#' @noRd
variance_stage_values <- function(stage, what, rows, call) {
  held <- stage[[what]]
  role <- switch(what, aux = "balancing variables",
    bounds = "bound variables", "coordinates")
  if (is_null(held)) {
    abort_variance_form("Stage {stage$stage} records no {role}.", call = call)
  }
  values <- held$values[rows, , drop = FALSE]
  if (is_null(held$values) || any(!is.finite(values))) {
    columns <- if (length(held$missing)) {
      held$missing
    } else {
      colnames(held$values)
    }
    abort_samplyr(
      c(
        "The variance form of stage {stage$stage} reads its {role} from the
         sample's rows, which no longer hold them as finite numbers.",
        "x" = "Columns: {.field {columns}}.",
        "i" = "Keep the columns the draw used on the sample."
      ),
      class = "samplyr_error_variance_columns_missing",
      call = call
    )
  }
  values
}

#' @noRd
check_variance_input_prob <- function(prob, unit, wr, stage, call) {
  bad <- is_null(prob) || any(!is.finite(prob)) || any(prob <= 0) ||
    (!wr && any(prob > 1 + 100 * .Machine$double.eps))
  first <- !duplicated(unit)
  if (bad || any(prob != prob[first][match(unit, unit[first])])) {
    abort_variance_form(
      "Stage {stage} records invalid probabilities for its units.",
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
build_variance_form <- function(input, psd = "refuse",
                                systematic = "approximate",
                                balanced = "approximate", neighbors = 3L,
                                minimum_replacement = "approximate",
                                call = rlang::caller_env()) {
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
    family <- variance_stage_family(s, call, balanced = balanced,
      minimum_replacement = minimum_replacement)
    # A balanced draw made once over the strata of a parent is one block.
    unit_pool <- if (identical(family, "deville_tille")) {
      s$block[first]
    } else {
      s$pool[first]
    }
    pools <- unique(unit_pool)
    members <- lapply(pools, function(p) which(unit_pool == p))
    sd_form <- variance_systematic_form(s, systematic, call)
    if (!is_null(sd_form)) {
      # Successive differences run in the sampler's order.
      members <- lapply(members, function(m) {
        m[order(s$order$position[s$unit[first[m]]])]
      })
    }
    blocks <- lapply(seq_along(members), function(b) {
      m <- members[[b]]
      where <- paste0("stage ", s$stage, ", pool ", b)
      block <- variance_stage_kernel(s, s$unit[first[m]], s$prob[first[m]],
        where, psd, call, sd_form = sd_form, family = family,
        rows = first[m], neighbors = neighbors)
      multiplier <- unique(s$multiplier[first[m]])
      if (length(multiplier) != 1L) {
        abort_variance_form("A pool's units differ in their multiplier.",
          call = call)
      }
      variance_block_scale(block, multiplier)
    })
    terms[[length(terms) + 1L]] <- variance_term(unit, blocks, members,
      n_units = length(ids), call = call)
  }
  variance_form(terms, nrow(input$rows), call = call)
}

#' Methods whose kernel reads the sampled units' joint probabilities
#' @noRd
variance_joint_methods <- c("pps_cps", "pps_sampford")

#' The stage's joint inclusion probabilities, indexed by its units
#'
#' `joint_expectation()` gives one matrix per stage over the stage's units
#' in order of first appearance among its own rows, which hold fewer zero
#' rows than the variance input's. Units are matched by the values that
#' identify them, and the matrix diagonal must equal each unit's recorded
#' probability.
#' @return A list with the matrix and `index`, the matrix row of each of the
#'   input's units at this stage.
#' @noRd
variance_stage_joint <- function(x, df, design, stages, pos, unit, prob,
                                 call, element = NULL) {
  i <- stages[pos]
  matrix <- tryCatch(
    joint_expectation(x, stages = i)[[i]],
    samplyr_error_digest_summarized = function(e) {
      abort_samplyr(
        c(
          "Stage {i}'s exact joint probabilities cannot be computed from
           this sample's record.",
          "x" = "The frame digest summarized the stage's selection chances,
                 and the joint probabilities of {.val {design$stages[[i]]$draw_spec$method}}
                 depend on every unit's chance.",
          "i" = "Execute the design with {.code frame_digest = \"full\"} to
                 keep them."
        ),
        class = "samplyr_error_variance_joint_unavailable",
        parent = e,
        call = call
      )
    }
  )
  rows <- stage_unit_rows(
    export_rows(x, design, stages, notify = FALSE, call = call), i
  )
  own_key <- variance_unit_key(df, design, stages, pos, element)
  joint_key <- unique(variance_unit_key(rows, design, stages, pos, element))
  first <- !duplicated(unit)
  index <- rep(NA_integer_, max(unit))
  index[unit[first]] <- match(own_key[first], joint_key)
  # Placeholders below their record's stage have no unit in the matrix.
  real <- unit[first][!is.na(index[unit[first]])]
  if (is_null(matrix) || nrow(matrix) != length(joint_key) ||
      !isTRUE(all.equal(diag(matrix)[index[real]],
        prob[first][match(real, unit[first])], tolerance = 1e-10))) {
    abort_variance_form(
      "The joint probabilities of stage {i} do not match its units.",
      call = call
    )
  }
  list(matrix = matrix, index = index)
}

#' The joint probabilities of a Brewer stage, where the record gives them
#'
#' Brewer's method has exact joint probabilities for two draws in a pool,
#' which Sen-Yates-Grundy can use. They need every unit's chance, so a
#' sample whose record does not give them, as when its digest summarized
#' them or the stage draws a certainty plan's zones, keeps Brewer's
#' approximation, and NULL is returned. Any refusal of the joint
#' probabilities falls back that way, since the approximation needs none,
#' unless they are `required`, and the refusal is then raised. Pools of
#' more draws keep the approximation, so the warning about their
#' approximate matrix is not raised here.
#' @noRd
variance_brewer_joint <- function(x, df, design, stages, pos, unit, prob,
                                  call, required = FALSE) {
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
#' The frame digest records it (`selected$unit_id`, numbered across pools),
#' linked to the sample's rows by `sample_row`, the `.sample_id` of the row,
#' at an element stage and by the unit's key at a clustered one. The key is rebuilt on the input's rows
#' with the digest's own function. Units placed nowhere, placed twice, or
#' sharing a position within a pool leave the order unknown.
#' @return A list with `position`, per unit id (NA where unknown), and
#'   `status`: "ok", "no_digest" or "unmatched".
#' @noRd
variance_stage_order <- function(x, df, design, stages, pos, unit, pool) {
  i <- stages[pos]
  digest <- get_frame_digest(x)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(list(position = NULL, status = "no_digest"))
  }
  stage <- Filter(function(s) identical(s$stage_id, i), digest$stages)
  selected <- if (length(stage)) stage[[1]]$selected
  if (is_null(selected) || nrow(selected) == 0L) {
    return(list(position = NULL, status = "no_digest"))
  }
  cluster_vars <- design$stages[[i]]$clusters$vars
  row_position <- if (is_null(cluster_vars)) {
    # The sample's row identity, which a reordering of its rows keeps.
    if (is_null(selected$sample_row) || is_null(df$.sample_id)) {
      return(list(position = NULL, status = "unmatched"))
    }
    selected$unit_id[match(df$.sample_id, selected$sample_row)]
  } else {
    key_vars <- c(
      intersect(collect_ancestor_cluster_vars(design, i), names(df)),
      cluster_vars
    )
    if (is_null(selected$key) || !all(key_vars %in% names(df))) {
      return(list(position = NULL, status = "unmatched"))
    }
    keys <- digest_path_keys(df, seq_len(nrow(df)), key_vars)
    selected$unit_id[match(keys, selected$key)]
  }
  first <- !duplicated(unit)
  position <- rep(NA_integer_, max(unit))
  position[unit[first]] <- as.integer(row_position[first])
  # A unit's rows must agree, and units of one pool must not share one.
  agrees <- tapply(row_position, unit, function(p) length(unique(p)) == 1L)
  placed <- !is.na(position[unit[first]])
  clash <- anyDuplicated(
    paste(pool[first], position[unit[first]])[placed]
  ) > 0L
  if (!all(agrees) || clash) {
    return(list(position = NULL, status = "unmatched"))
  }
  list(position = position, status = "ok")
}

#' Values identifying each row's stage unit: strata and clusters of every
#' stage down to this one, and the sample row for an element stage, or what
#' `element` gives where a unit holds several rows
#' @noRd
variance_unit_key <- function(df, design, stages, pos, element = NULL) {
  vars <- unlist(lapply(stages[seq_len(pos)], function(k) {
    spec <- design$stages[[k]]
    c(spec$strata$vars, spec$clusters$vars)
  }))
  parts <- as.list(df[unique(vars)])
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
variance_stage_kernel <- function(stage, units, prob, where, psd, call,
                                  sd_form = NULL,
                                  family = variance_stage_family(stage, call),
                                  rows = NULL, neighbors = 3L) {
  n <- length(prob)
  if (identical(family, "poisson")) {
    return(variance_kernel_poisson(prob))
  }
  # A block over several strata needs two units in each of them.
  strata <- if (identical(family, "deville_tille")) stage$pool[rows]
  if (n < 2L || (!is_null(strata) && any(tabulate(match(strata, strata)) == 1L))) {
    abort_samplyr(
      c(
        "Stage {stage$stage} has a stratum with one sampled unit that was not
         taken with certainty.",
        "i" = "Its variance cannot be estimated from one unit. Collapse the
               strata before sampling."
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
  # Two draws of Brewer's method have exact joint probabilities, and a
  # stage of the Brewer family holds a joint matrix only for that method.
  if (identical(family, "brewer") && n == 2L && !is_null(stage$joint)) {
    family <- "syg"
  }
  switch(family,
    srs = variance_kernel_srswor(n, prob[1L]),
    wr = variance_kernel_wr(n),
    brewer = variance_kernel_brewer(prob),
    pmr_wr = variance_kernel_pmr_wr(stage$pmr$hits[rows]),
    pmr_brewer = variance_kernel_pmr_brewer(stage$pmr$frac[rows],
      stage$pmr$hits[rows], where, psd = psd, call = call),
    pmr_syg = {
      idx <- stage$joint$index[units]
      variance_kernel_pmr_syg(stage$pmr$frac[rows], stage$pmr$whole[rows],
        stage$pmr$hits[rows], stage$joint$matrix[idx, idx, drop = FALSE],
        where, psd = psd, call = call)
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
      size <- outer(strata, unique(strata), "==") + 0
      variance_kernel_deville_tille(prob, cbind(size, aux / prob, bounds),
        where, call = call)
    },
    local_mean = {
      spread <- variance_stage_values(stage, "spread", rows, call)
      found <- sondage::spread_neighbors(spread, seq_len(n),
        k = min(neighbors, n - 1L))
      variance_kernel_local_mean(found$unit, found$neighbor, n, call = call)
    },
    syg = {
      idx <- stage$joint$index[units]
      variance_kernel_syg(prob, stage$joint$matrix[idx, idx, drop = FALSE],
        where, psd = psd)
    }
  )
}

#' The successive-difference form a systematic stage takes, or NULL
#'
#' NULL for a stage that is not systematic or keeps today's approximation.
#' A successive-difference form needs the sampler's order, so a stage whose
#' order the record does not give is refused.
#' @noRd
variance_systematic_form <- function(stage, systematic, call) {
  if (!isTRUE(stage$systematic_draw) || identical(systematic, "approximate")) {
    return(NULL)
  }
  if (!is_null(stage$pmr)) {
    abort_samplyr(
      c(
        "Successive differences are not given to stage {stage$stage}, drawn
         with minimum replacement.",
        "i" = "Use {.code systematic = \"approximate\"}."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  if (!identical(stage$order$status, "ok")) {
    abort_samplyr(
      c(
        "Stage {stage$stage}'s successive differences need the order the
         sampler used, which this sample does not record.",
        "x" = if (identical(stage$order$status, "no_digest")) {
          "The sample carries no frame digest."
        } else {
          "The frame digest's positions do not match the sample's units."
        },
        "i" = "Execute with the default {.code frame_digest = \"summary\"},
               or use {.code systematic = \"approximate\"}."
      ),
      class = "samplyr_error_variance_sort_unavailable",
      call = call
    )
  }
  systematic
}

#' The variance family of a stage, or a refusal for what has no kernel yet
#' @noRd
variance_stage_family <- function(stage, call, balanced = "approximate",
                                  minimum_replacement = "approximate") {
  method <- stage$method
  declared <- stage$variance_family
  # A systematic walk never selects some pairs together, so its joint
  # expectations give no unbiased form.
  pmr_family <- if (identical(minimum_replacement, "approximate")) {
    "pmr_wr"
  } else if (identical(minimum_replacement, "brewer")) {
    "pmr_brewer"
  } else if (!identical(method, "pps_systematic_mr")) {
    "pmr_syg"
  }
  balanced_family <- if (identical(balanced, "deville_tille")) {
    "deville_tille"
  } else {
    "brewer"
  }
  # A stage both balanced and spread has no form of its own here.
  spatial_family <- if (!isTRUE(stage$balanced_and_spread)) "local_mean"
  family <- if (!is_null(declared)) {
    switch(declared, srs = "srs", pps_brewer = "brewer", poisson = "poisson",
      wr = "wr", balanced = balanced_family,
      systematic = "brewer", spatial = spatial_family, pmr = pmr_family,
      NULL)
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
  } else if (method %in% c("pps_brewer", "pps_sps", "pps_pareto",
                            "pps_systematic")) {
    "brewer"
  }
  if (is_null(family)) {
    reason <- if (identical(declared, "pmr") || method %in% pmr_methods) {
      "A systematic walk never selects some pairs of units together, so the
       exact form of {.code minimum_replacement = \"syg\"} does not exist
       for it."
    } else if (identical(declared, "spatial")) {
      "A sample both balanced and spread has no variance form here yet."
    } else if (!is_null(declared)) {
      "Its registration declares no variance family these replicates can
       use."
    } else {
      "It has no variance form here yet."
    }
    abort_samplyr(
      c(
        "Generalized replicates cannot represent stage {stage$stage}, drawn
         with {.val {method}}.",
        "x" = reason,
        "i" = "{.code type = \"subbootstrap\"} gives a generic bootstrap
               for this stage."
      ),
      class = "samplyr_error_variance_method_unsupported",
      call = call
    )
  }
  family
}

#' The variance of the weighted total of y under the input's form
#' @noRd
variance_input_total <- function(input, form, y) {
  u <- input$weight * y
  u[input$weight == 0] <- 0
  variance_form_quad(form, u)[1, 1]
}
