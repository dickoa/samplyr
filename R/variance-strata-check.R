#' Check declared variance strata against the frame of a stage
#'
#' The variance strata must be a frame column constant within each design
#' stratum and known wherever units are selected in a stratum, and each
#' variance stratum requires two units selected outside certainty, counted
#' from the resolved sample sizes. A design stratum collapsed although its
#' variance could be estimated alone is reported once.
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
        "{.arg variance_strata} must be known on every row of a stratum in
         which units are selected.",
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
        "x" = "{.field {cols}} {?has/have} several values in
               {length(g$split)} strat{?um/a}: {format_label_sample(labels)}.",
        "i" = "A variance stratum collapses whole design strata, so a design
               stratum cannot be split between two variance strata."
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
        "A variance stratum with units selected outside certainty must
         contain at least two such units.",
        "x" = "{length(lonely)} variance strat{?um/a} {?has/have} one:
               {format_label_sample(labels)}.",
        "i" = if (length(ancestors)) {
          "A label of {.arg variance_strata} collapses strata within one
           parent unit only. In {.arg variance_strata}, collapse such a
           stratum with another stratum of the same parent unit."
        } else {
          "In {.arg variance_strata}, collapse such a stratum with another
           stratum."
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
    inform_samplyr(
      c(
        "{length(labels)} strat{?um/a} collapsed by {.arg variance_strata}
         {?has/have} two units or more selected outside certainty, so
         {?its/their} variance could be estimated without collapsing:
         {format_label_sample(labels)}.",
        "i" = "{cli::qty(length(labels))}Collapsing {?it/them} adds the differences
               between the strata of {?its/their} variance strat{?um/a} to the
               variance."
      ),
      class = "samplyr_message_variance_strata_collapsed",
      stage = stage_idx,
      operation = "variance_strata_collapsed"
    )
  }
  invisible(NULL)
}

#' The declared variance stratum of each pool, within its parent
#'
#' A `missing` field when the columns are missing in a pool with units drawn
#' outside certainty, a `split` field listing such pools whose rows
#' disagree, or the group of each pool. A pool with no units drawn, such as a
#' take-all stratum, requires no value and keeps the value of its first row.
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

#' The selection pools of a stage with their declared variance strata
#'
#' The pool of each frame row, the parent that contains each pool, the number of
#' units drawn outside certainty in each pool and its target, read from the
#' resolved sample sizes. A later stage is resolved within every parent in the
#' frame. `NULL` when the stage declares none, the frame lacks the columns or
#' the sample sizes do not resolve.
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
    # A take-all pool contributes no variance at this stage.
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

#' The variance strata of one stage of an export
#'
#' The design strata, unless coarser groups are read for the variance of the
#' stage: the groups into which a certainty plan pairs its zones when it
#' draws one PSU per zone, or the groups that
#' `stratify_by(variance_strata = )` declares. A unit of a group that
#' collapses several design strata or zones is read as drawn with
#' replacement at that stage (`collapsed`). A declared group equal to one
#' design stratum keeps the form of the design. Units selected with
#' certainty remain outside every group. The design strata still define the
#' scope of selection, draw identity and joint moments. At a later stage a
#' declared label identifies a group inside its parent unit only, so groups
#' and pools are read within each parent.
#' @return A list with `vars`, the columns of the variance strata,
#'   `design`, the columns of the selection pools, `collapsed`, one logical
#'   per row, and `source`, `"design"`, `"plan"` or `"declared"`.
#' @noRd
stage_variance_strata <- function(df, design, stage_idx) {
  stage_spec <- design$stages[[stage_idx]]
  design_vars <- stage_spec$strata$vars %||% character(0)
  zone_col <- stage_column("zone", stage_idx)
  if (zone_col %in% names(df)) {
    design_vars <- c(design_vars, zone_col)
  }
  certain <- rep(FALSE, nrow(df))
  flag <- df[[stage_column("certainty", stage_idx)]]
  if (!is_null(flag)) {
    certain <- flag %in% TRUE
  }
  group_col <- stage_column("variance_stratum", stage_idx)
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
    # A unit of probability one, as in a take-all stratum, is certain.
    weight <- df[[stage_column("weight", stage_idx)]]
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

#' The units of a resolved pool that are certainty units
#'
#' Those selected by a certainty rule, and those whose inclusion
#' probability or expected hits reach one, as a unit capped by its size,
#' which an export also reads as certain.
#' @noRd
pool_certain_count <- function(p) {
  capped <- if (length(p$chance) == p$N) {
    which(is_certainty_probability(p$chance))
  }
  length(union(p$certain, capped))
}

#' The parent unit of each row at a stage: its units and strata at every
#' stage above, which distinguish units with the same id under different
#' parents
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
