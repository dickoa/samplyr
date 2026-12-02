## Variance strata: the strata a variance estimator reads at one stage

#' The variance strata of one stage of an export
#'
#' The design strata, unless the stage's variance reads coarser groups: the
#' groups a certainty plan pairs its zones into when it draws one PSU per
#' zone, or the groups `stratify_by(variance_strata = )` declares. A unit of
#' a group that pools several design strata or zones is read as drawn with
#' replacement at that stage (`collapsed`). A declared group equal to one
#' design stratum keeps the design's form. Units taken with certainty stay
#' out of every group. The design strata keep scoping selection, draw
#' identity and joint moments.
#' At a later stage a declared label names a group inside its parent unit
#' only, so groups and pools are read within each parent.
#' @return A list with `vars`, the columns of the variance strata,
#'   `design`, the columns of the selection pools, `collapsed`, one logical
#'   per row, and `source`, `"design"`, `"plan"` or `"declared"`.
#' @noRd
stage_variance_strata <- function(df, design, stage_idx) {
  stage_spec <- design$stages[[stage_idx]]
  design_vars <- stage_spec$strata$vars %||% character(0)
  zone_col <- paste0(".zone_", stage_idx)
  if (zone_col %in% names(df)) {
    design_vars <- c(design_vars, zone_col)
  }
  certain <- rep(FALSE, nrow(df))
  flag <- df[[paste0(".certainty_", stage_idx)]]
  if (!is_null(flag)) {
    certain <- flag %in% TRUE
  }
  group_col <- paste0(".variance_group_", stage_idx)
  if (group_col %in% names(df)) {
    return(list(
      vars = group_col,
      design = design_vars,
      collapsed = !certain & !is.na(df[[group_col]]),
      source = "plan"
    ))
  }
  declared <- stage_spec$strata$variance_strata
  if (!is_null(declared) && all(declared %in% names(df))) {
    # A unit of probability one, as in a stratum taken whole, is certain.
    weight <- df[[paste0(".weight_", stage_idx)]]
    if (!is_null(weight)) {
      certain <- certain | is_certainty_probability(1 / weight)
    }
    parent <- variance_parent_ids(df, design, stage_idx)
    group <- vctrs::vec_group_id(vctrs::vec_cbind(
      vctrs::new_data_frame(list(.parent = parent)),
      df[declared]
    ))
    pool <- vctrs::vec_group_id(vctrs::vec_cbind(
      vctrs::new_data_frame(list(.parent = parent)),
      df[design_vars]
    ))
    drawn <- !certain
    # The design strata each group's drawn units come from.
    pooled <- tapply(pool[drawn], group[drawn], function(d) {
      length(unique(d)) > 1L
    })
    collapsed <- drawn & group %in% as.integer(names(pooled)[pooled])
    return(list(
      vars = declared,
      design = design_vars,
      collapsed = collapsed,
      certain = certain,
      source = "declared"
    ))
  }
  list(
    vars = design_vars,
    design = design_vars,
    collapsed = rep(FALSE, nrow(df)),
    source = "design"
  )
}

#' The parent unit of each row at a stage: its units and strata at every
#' stage above, so ids that repeat across parents stay apart
#' @noRd
variance_parent_ids <- function(df, design, stage_idx) {
  parent <- rep(1L, nrow(df))
  for (j in seq_len(stage_idx - 1L)) {
    spec <- design$stages[[j]]
    parts <- vctrs::new_data_frame(list(
      parent = parent,
      unit = spec_stage_unit(df, spec, j)$id
    ))
    if (length(spec$strata$vars)) {
      parts$stratum <- vctrs::vec_group_id(df[spec$strata$vars])
    }
    parent <- vctrs::vec_group_id(parts)
  }
  as.integer(parent)
}

## Declared variance strata, checked before any draw

#' Refuse variance strata on a stage that does not draw fixed counts
#'
#' The collapsed estimator's expectation is known under fixed counts
#' without replacement drawn independently in each stratum. A contrast
#' between the units a random-size draw happened to take is not its
#' variance, a draw balanced over all strata at once can make the contrast
#' smaller than the variance, and stages drawn with replacement are not
#' covered yet.
#' @noRd
check_variance_strata_method <- function(
  strata,
  draw_spec,
  call = caller_env()
) {
  if (is_null(strata$variance_strata) || is_null(draw_spec)) {
    return(invisible(NULL))
  }
  random <- is_random_size_method(draw_spec)
  joint <- identical(draw_spec$method, "cube") ||
    isTRUE(draw_spec$method_supports_strata)
  if (!random && !joint && !is_multi_hit_method(draw_spec)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg variance_strata} needs a stage drawn with fixed counts without
       replacement, independently in each stratum.",
      "x" = if (random) {
        "{.val {draw_spec$method}} draws a random number of units, and a
         contrast between the units one draw happened to take is not its
         variance."
      } else if (joint) {
        "{.val {draw_spec$method}} draws all strata at once, so the strata
         of a group are not drawn independently and the contrast between
         them can fall below their variance."
      } else {
        "{.val {draw_spec$method}} can select a unit more than once, which
         variance strata do not cover yet."
      },
      "i" = "Remove {.arg variance_strata}, or draw the stage with a
             fixed-size method without replacement."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' The selection pools of a stage with their declared variance strata
#'
#' The pool of each frame row, the parent each pool sits in, the units each
#' pool draws outside certainty and its target, read from the resolved
#' takes. A later stage is resolved within every parent the frame lists.
#' `NULL` when the stage declares none, the frame lacks the columns or the
#' takes do not resolve.
#' @noRd
declared_variance_pools <- function(design, stage_idx, frame) {
  strata <- design$stages[[stage_idx]]$strata
  cols <- strata$variance_strata
  if (is_null(cols) || nrow(frame) == 0L || !all(cols %in% names(frame))) {
    return(NULL)
  }
  ancestors <- collect_ancestor_cluster_vars(design, stage_idx)
  if (stage_idx > 1L && length(ancestors) == 0L) {
    return(NULL)
  }
  registry <- if (stage_idx > 1L) {
    keys <- unique(digest_path_keys(frame, seq_len(nrow(frame)), ancestors))
    stats::setNames(seq_along(keys), keys)
  }
  resolved <- tryCatch(
    resolve_exante_pools(design, stage_idx, frame, registry),
    samplyr_exante_unresolvable = function(e) NULL,
    samplyr_error_exante_unsupported = function(e) NULL
  )
  if (is_null(resolved)) {
    return(NULL)
  }
  pools <- resolved$pools
  pool_of <- rep(NA_integer_, nrow(frame))
  for (i in seq_along(pools)) {
    pool_of[pools[[i]]$rows] <- i
  }
  list(
    cols = cols,
    ancestors = ancestors,
    label_vars = unique(c(ancestors, strata$vars)),
    pools = pools,
    pool_of = pool_of,
    parent = vapply(pools, function(p) as.integer(p$parent), integer(1)),
    first_row = vapply(pools, function(p) p$first_row, integer(1)),
    # A pool taken whole draws nothing that has a variance.
    drawn = vapply(
      pools,
      function(p) {
        if (p$n_target >= p$N) 0 else p$n_target - pool_certain_count(p)
      },
      numeric(1)
    ),
    takes = vapply(pools, function(p) p$n_target, numeric(1)),
    pools_n = vapply(pools, function(p) p$N, numeric(1)),
    n_certain = vapply(pools, pool_certain_count, numeric(1)),
    n_rule_certain = vapply(pools, function(p) length(p$certain), numeric(1))
  )
}

#' The units of a resolved pool that are certain
#'
#' Those a certainty rule takes, and those whose chance reaches one, as a
#' unit capped by its size, which an export reads as certain too.
#' @noRd
pool_certain_count <- function(p) {
  capped <- if (length(p$chance) == p$N) {
    which(is_certainty_probability(p$chance))
  }
  length(union(p$certain, capped))
}

#' The declared variance stratum of each pool, within its parent
#'
#' A `missing` field when the columns are missing where a pool draws units
#' outside certainty, a `split` field naming such pools whose rows disagree,
#' or the group of each pool. A pool that draws nothing, such as a stratum
#' taken whole, needs no value and keeps the value of its first row.
#' @noRd
declared_pool_groups <- function(x, frame) {
  value <- frame[x$cols]
  draws <- !is.na(x$pool_of) & x$drawn[x$pool_of] > 0
  missing <- !stats::complete.cases(value) & draws
  if (any(missing)) {
    return(list(missing = missing))
  }
  known <- !is.na(x$pool_of)
  per_pool <- vctrs::vec_unique(vctrs::vec_cbind(
    vctrs::new_data_frame(list(.pool = x$pool_of[known])),
    value[known, , drop = FALSE]
  ))
  repeated <- duplicated(per_pool$.pool)
  split <- unique(per_pool$.pool[repeated & x$drawn[per_pool$.pool] > 0])
  if (length(split) > 0L) {
    return(list(split = split))
  }
  per_pool <- per_pool[!repeated, , drop = FALSE]
  per_pool <- per_pool[order(per_pool$.pool), , drop = FALSE]
  group <- vctrs::vec_group_id(vctrs::vec_cbind(
    vctrs::new_data_frame(list(.parent = x$parent[per_pool$.pool])),
    per_pool[x$cols]
  ))
  list(pool = per_pool$.pool, group = as.integer(group))
}

#' The frame a stage draws from, in a single frame or a list of registers
#' @noRd
variance_strata_stage_frame <- function(frame, stage_idx) {
  if (is.data.frame(frame)) {
    return(frame)
  }
  if (is.list(frame) && stage_idx <= length(frame)) frame[[stage_idx]]
}

#' The number of declared variance strata holding drawn units
#'
#' Read from the frame as `check_variance_strata()` reads it, and `NA` when
#' the grouping is missing where a stratum draws or splits a stratum.
#' @noRd
count_declared_variance_strata <- function(design, stage_idx, frame) {
  x <- declared_variance_pools(design, stage_idx, frame)
  if (is_null(x)) {
    return(NA_integer_)
  }
  g <- declared_pool_groups(x, frame)
  if (is_null(g$group)) {
    return(NA_integer_)
  }
  length(unique(g$group[x$drawn[g$pool] > 0]))
}

#' Check declared variance strata against the frame a stage draws from
#'
#' The grouping must be a frame column constant within each design stratum
#' and known wherever a stratum draws units, and each variance stratum needs
#' two drawn units outside certainty, counted from the resolved takes. A
#' variance stratum that pools a design stratum able to give its own
#' variance is reported once.
#' @noRd
check_variance_strata <- function(
  design,
  stage_idx,
  frame,
  call = caller_env()
) {
  x <- declared_variance_pools(design, stage_idx, frame)
  if (is_null(x)) {
    return(invisible(NULL))
  }
  cols <- x$cols
  ancestors <- x$ancestors
  g <- declared_pool_groups(x, frame)
  if (!is_null(g$missing)) {
    labels <- unique(key_labels(
      frame[g$missing, , drop = FALSE],
      x$label_vars
    ))
    abort_samplyr(
      c(
        "{.arg variance_strata} must be known on every row of a stratum that
         draws units.",
        "x" = "{.field {cols}} {?is/are} missing on {sum(g$missing)}
               row{?s}, in {length(labels)} strat{?um/a}:
               {format_label_sample(labels)}."
      ),
      class = "samplyr_error_variance_strata_mapping",
      call = call
    )
  }
  if (!is_null(g$split)) {
    labels <- key_labels(
      frame[x$first_row[g$split], , drop = FALSE],
      x$label_vars
    )
    abort_samplyr(
      c(
        "{.arg variance_strata} must be constant within each design
         stratum.",
        "x" = "{.field {cols}} take{?s/} several values in {length(g$split)}
               strat{?um/a}: {format_label_sample(labels)}.",
        "i" = "Variance strata group whole design strata. A stratum cannot
               be split between them."
      ),
      class = "samplyr_error_variance_strata_split",
      call = call
    )
  }
  drawn <- x$drawn[g$pool]
  in_group <- tapply(drawn, g$group, sum)
  lonely <- which(in_group > 0 & in_group < 2)
  if (length(lonely) > 0L) {
    first <- x$first_row[g$pool[match(
      as.integer(names(in_group))[lonely],
      g$group
    )]]
    labels <- key_labels(
      frame[first, , drop = FALSE],
      unique(c(ancestors, cols))
    )
    abort_samplyr(
      c(
        "Each variance stratum needs two drawn units outside certainty.",
        "x" = "{length(lonely)} variance strat{?um/a} draw{?s/} one:
               {format_label_sample(labels)}.",
        "i" = if (length(ancestors)) {
          "A label groups strata within its parent unit only. Group such a
           stratum with another of the same parent in
           {.arg variance_strata}."
        } else {
          "Group such a stratum with another in {.arg variance_strata}."
        }
      ),
      class = "samplyr_error_variance_strata_singleton",
      call = call
    )
  }
  n_groups <- tabulate(g$group[drawn > 0], nbins = max(c(0L, g$group)))
  alone_ok <- drawn >= 2 & n_groups[g$group] > 1L
  if (any(alone_ok)) {
    labels <- key_labels(
      frame[x$first_row[g$pool[alone_ok]], , drop = FALSE],
      x$label_vars
    )
    cli_inform(
      c(
        "{length(labels)} strat{?um/a} pooled in {.arg variance_strata}
         draw{?s/} two units or more and could give {?its/their} own
         variance: {format_label_sample(labels)}.",
        "i" = "Pooling it adds the differences between the strata of its
               variance stratum to the variance."
      ),
      class = "samplyr_message_variance_strata_pooled",
      stage = stage_idx,
      operation = "variance_strata_pooled"
    )
  }
  invisible(NULL)
}

## Routes that do not read declared variance strata yet

#' Whether any stage of a design declares variance strata
#' @noRd
design_declares_variance_strata <- function(design) {
  any(vapply(
    design$stages,
    function(stage) !is_null(stage$strata$variance_strata),
    logical(1)
  ))
}

#' Whether the stages a sample has drawn declare variance strata
#'
#' A declaration on a stage not drawn yet takes no part in the variance.
#' @noRd
sample_declares_variance_strata <- function(
  s,
  stages = get_stages_executed(s)
) {
  design <- get_design(s)
  design$stages <- design$stages[stages]
  design_declares_variance_strata(design)
}

#' Whether a sample or one of its earlier phases declares variance strata
#'
#' Each phase is read for the stages the next one was drawn from.
#' @noRd
sample_chain_declares_variance_strata <- function(x) {
  s <- x
  stages <- get_stages_executed(x)
  while (is_tbl_sample(s)) {
    if (sample_declares_variance_strata(s, stages)) {
      return(TRUE)
    }
    prev <- attr(s, "metadata")$prev_phase
    s <- prev$sample
    if (is_tbl_sample(s)) {
      stages <- prev$stages %||% get_stages_executed(s)
    }
  }
  FALSE
}

#' The route of a sample that composes declared variance strata, or NULL
#'
#' Phases (two-phase samples, occasions and windows), shared weights and
#' settled reserves build their variance from more than the stage's own
#' draw, and each needs its own derivation before it reads the declaration.
#' @noRd
variance_strata_route <- function(x) {
  if (!sample_chain_declares_variance_strata(x)) {
    return(NULL)
  }
  if (!is_null(attr(x, "metadata")$prev_phase)) {
    variance_strata_phase_route
  } else if (identical(sample_weight_contract(x), "shared")) {
    "a sample with shared weights"
  } else if (holds_settled_reserve(x)) {
    "a settled reserve"
  }
}

variance_strata_phase_route <-
  "a sample drawn in phases, such as an occasion or a window"

#' Refuse a route that composes a sample with declared variance strata
#' @noRd
check_variance_strata_route <- function(x, fn_name, call = caller_env()) {
  route <- variance_strata_route(x)
  if (is_null(route)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not read declared variance strata for {route}.",
      "x" = "Its variance composes more than the stage's own draw, and that
             composition is not derived with variance strata yet.",
      "i" = "Export the sample the strata were declared on, or remove
             {.arg variance_strata}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' The row of an export that refuses declared variance strata on its route
#'
#' Both exports refuse the route right after PRNs reused across hits, and
#' random groups repeat the whole design instead.
#' @noRd
variance_strata_route_row <- function(row, route, decided_by) {
  if (
    is_null(route) ||
      identical(row$status, "not applicable") ||
      identical(row$estimator, "Random groups") ||
      identical(row$class, "samplyr_error_prn_repeated_parent")
  ) {
    return(row)
  }
  row$status <- "refused"
  row$decided_by <- decided_by
  row$class <- "samplyr_error_variance_strata_unsupported"
  row$note <- paste0("Declared variance strata are not read for ", route)
  row$phase <- NA_integer_
  row$stage <- NA_integer_
  row$sample_risk <- NA_character_
  row
}

#' Refuse a frame stack whose components declare variance strata
#' @noRd
check_stack_variance_strata <- function(x, fn_name, call = caller_env()) {
  declared <- vapply(x, sample_declares_variance_strata, logical(1))
  if (!any(declared)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} does not read declared variance strata in a frame
       stack.",
      "x" = "Frame{?s} {.val {names(x)[declared]}} declare{?s/} them, and
             the variance of a stack is not derived with them yet.",
      "i" = "Export each frame's sample on its own, or remove
             {.arg variance_strata}."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' Refuse a joint matrix for a stage read in pooled variance strata
#'
#' Its units are read as drawn with replacement, which no joint inclusion
#' probability describes.
#' @noRd
check_collapsed_joint <- function(df, design, stage_idx, call = caller_env()) {
  collapsed <- stage_variance_strata(df, design, stage_idx)$collapsed
  if (!any(collapsed)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.arg pps} cannot give joint inclusion probabilities to
       {stage_token(design, stage_idx)}, which pools strata in its variance
       strata.",
      "x" = "The pooled units are read as drawn with replacement, which a
             joint matrix does not describe.",
      "i" = "Export without {.arg pps}, which reads the pooled strata with
             replacement."
    ),
    class = "samplyr_error_variance_strata_unsupported",
    call = call
  )
}

#' Whether every unit a stage drew outside certainty is read in pooled
#' variance strata
#' @noRd
stage_all_collapsed <- function(df, design, stage_idx) {
  variance <- stage_variance_strata(df, design, stage_idx)
  certain <- variance$certain %||%
    (df[[paste0(".certainty_", stage_idx)]] %in% TRUE)
  any(variance$collapsed) && all(variance$collapsed | certain)
}

## What the variance preflight reads of declared variance strata

#' Whether each declaring stage pools design strata, from the sample or the
#' frame
#'
#' One entry per stage that declares variance strata. `known` is FALSE from
#' the design alone, which cannot tell whether a variance stratum holds one
#' design stratum or several. `pooled` says some units are read in pooled
#' strata, `kept` that some drawn units keep their design form, and
#' `certain` that some units are certain or in a stratum taken whole. At a
#' later stage the frame lists parents a draw may not select, so it decides
#' only when every parent shows the same pattern.
#' @noRd
declared_variance_facts <- function(design, frame = NULL, sample = NULL) {
  declared <- which(vapply(
    design$stages,
    function(stage) !is_null(stage$strata$variance_strata),
    logical(1)
  ))
  if (length(declared) == 0L) {
    return(NULL)
  }
  lapply(stats::setNames(declared, declared), function(k) {
    declared_stage_facts(design, k, frame, sample)
  })
}

#' @noRd
declared_stage_facts <- function(design, k, frame, sample) {
  if (is_tbl_sample(sample)) {
    if (!k %in% get_stages_executed(sample)) {
      return(list(stage = k, known = FALSE))
    }
    df <- as.data.frame(sample)
    variance <- stage_variance_strata(df, design, k)
    certain <- variance$certain %||% rep(FALSE, nrow(df))
    certain1 <- export_stage1_certain(sample)
    return(list(
      stage = k,
      known = TRUE,
      pooled = any(variance$collapsed),
      kept = any(!variance$collapsed & !certain),
      certain = any(certain),
      rebuilt = first_stage_rebuilt(design, certain1),
      certain1 = certain1,
      decided_by = "sample"
    ))
  }
  frame <- variance_strata_stage_frame(frame, k)
  x <- if (is.data.frame(frame)) declared_variance_pools(design, k, frame)
  g <- if (!is_null(x)) declared_pool_groups(x, frame)
  if (is_null(g$group)) {
    return(list(stage = k, known = FALSE))
  }
  drawn <- x$drawn[g$pool] > 0
  per_group <- tabulate(g$group[drawn], nbins = max(c(0L, g$group)))
  pooled <- drawn & per_group[g$group] > 1L
  kept <- drawn & !pooled
  certain <- x$takes[g$pool] >= x$pools_n[g$pool] |
    x$n_certain[g$pool] > 0
  parent <- x$parent[g$pool]
  pattern <- unique(data.frame(
    pooled = as.vector(tapply(pooled, parent, any)),
    kept = as.vector(tapply(kept, parent, any))
  ))
  list(
    stage = k,
    known = nrow(pattern) <= 1L || stages_take_every_parent(design, k),
    pooled = any(pooled),
    kept = any(kept),
    certain = any(certain),
    rebuilt = k == 1L &&
      first_stage_rebuilt(
        design,
        any(x$n_rule_certain > 0) ||
          (length(design$stages) > 1L &&
            any(x$pools_n > 0 & x$takes >= x$pools_n))
      ),
    decided_by = "frame"
  )
}

#' Whether the generic replicate types rebuild stage 1 around certainty
#'
#' They do for a first stage drawn by PPS without replacement or holding
#' certainty units, and then read each certainty unit as a stratum of its
#' own, so a pooled stratum beside one is no mix of fractions there. With a
#' stage below, a unit of probability one, as in a stratum taken whole, is
#' such a unit.
#' @noRd
first_stage_rebuilt <- function(design, certainty) {
  identical(survey_stage_kind(design$stages[[1]]$draw_spec), "pps_wor") ||
    isTRUE(certainty)
}

#' Does a sample's stage 1 hold units the generic types convert as certain?
#'
#' Read from the spec the export builds, as it reads it.
#' @noRd
export_stage1_certain <- function(sample) {
  design <- get_design(sample)
  spec <- flag_probability_one(export_stage_spec(
    export_rows(sample, design, notify = FALSE),
    design,
    get_stages_executed(sample)
  ))
  any(spec$stage[[1]]$certainty %in% TRUE)
}

#' Whether every stage above `k` takes every unit of the frame
#'
#' Then every parent the frame lists is selected, so the frame decides what
#' stage `k` pools.
#' @noRd
stages_take_every_parent <- function(design, k) {
  if (k <= 1L) {
    return(TRUE)
  }
  for (j in seq_len(k - 1L)) {
    draw <- design$stages[[j]]$draw_spec
    whole <- identical(draw$frac, 1) && is_null(draw$n)
    if (!whole) {
      return(FALSE)
    }
  }
  TRUE
}

#' Whether every unit stage 1 drew outside certainty is read in pooled
#' variance strata
#'
#' `FALSE` when stage 1 declares none or some drawn unit keeps its design
#' stratum, `NA` when neither the frame nor the sample tells.
#' @noRd
declared_first_stage_pooled <- function(declared, stage) {
  fact <- Find(function(f) identical(f$stage, stage), declared %||% list())
  if (is_null(fact)) {
    return(FALSE)
  }
  if (!isTRUE(fact$known)) {
    return(NA)
  }
  fact$pooled && !fact$kept
}

#' One preflight row, read with the declared variance strata of each stage
#'
#' Every export that reads pooled strata approximates the variance within
#' each design stratum by the spread between them. survey's jackknife and
#' bootstrap refuse a first stage with pooled units beside any fraction,
#' RWYB a stage that pools some strata and keeps others, and a joint matrix
#' any pooled unit. Without a frame these are risks.
#' @noRd
declared_variance_row <- function(row, facts) {
  for (fact in facts) {
    row <- declared_stage_row(row, fact)
  }
  row
}

#' @noRd
declared_stage_row <- function(row, facts) {
  if (is_null(facts) || identical(row$status, "not applicable")) {
    return(row)
  }
  if (isTRUE(facts$known) && !facts$pooled) {
    return(row)
  }
  k <- facts$stage %||% 1L
  type <- regmatches(row$call, regexpr('type = "[A-Za-z0-9_]+"', row$call))
  type <- if (length(type)) gsub('type = |"', "", type) else NA_character_
  joint <- grepl("pps = ", row$call, fixed = TRUE)
  refusal <- if (joint && k == 1L) {
    "a joint matrix does not describe units read with replacement"
  } else if (
    k == 1L &&
      type %in% c("JK1", "JKn", "bootstrap") &&
      !isTRUE(facts$rebuilt) &&
      (facts$kept %||% TRUE || facts$certain %||% TRUE)
  ) {
    "survey's jackknife and bootstrap cannot read a pooled stratum beside
     one that keeps a sampling fraction"
  } else if (identical(type, "rwyb") && (facts$kept %||% TRUE)) {
    "RWYB takes one method per stage, and the stage pools some strata and
     keeps others"
  }
  if (identical(type, "random_groups")) {
    return(row)
  }
  if (!is_null(refusal)) {
    if (isTRUE(facts$known)) {
      # The export refuses the mix before survey refuses JK1 on a stratified
      # first stage.
      first <- !identical(row$status, "refused") ||
        (identical(type, "JK1") &&
          identical(row$class, "samplyr_error_svrep_conversion_failed"))
      if (first) {
        row$status <- "refused"
        row$class <- "samplyr_error_variance_strata_unsupported"
        row$note <- paste0("Stage ", k, " pools design strata, and ", refusal)
        row$decided_by <- facts$decided_by
        row$stage <- k
      }
      return(row)
    }
    risk <- paste0(
      "Refused when stage ",
      k,
      " pools design strata where ",
      refusal,
      " (samplyr_error_variance_strata_unsupported)"
    )
    row$sample_risk <- if (is.na(row$sample_risk)) {
      risk
    } else {
      paste(row$sample_risk, risk, sep = ". ")
    }
  }
  if (identical(row$status, "refused")) {
    return(row)
  }
  # These types replicate stage 1 and read a later stage only inside
  # certainty PSUs.
  first_only <- k > 1L && type %in% first_stage_replicate_types
  if (first_only && identical(facts$certain1, FALSE)) {
    return(row)
  }
  note <- paste0(
    "The variance strata of stage ",
    k,
    if (first_only) " enter only inside PSUs taken with certainty, where they",
    " read the units of pooled design strata as drawn with replacement, ",
    "which adds a nonnegative term between the strata"
  )
  row$status <- "approximate"
  row$note <- if (is.na(row$note)) note else paste(row$note, note, sep = ". ")
  if (identical(row$stage, NA_integer_)) {
    row$stage <- k
  }
  row
}
