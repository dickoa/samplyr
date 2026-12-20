#' The occasions of a window each primary unit is active at
#'
#' A unit's occasions are fixed by its panel, and a stratum's quotas fix how
#' many of its units share each set, so the sets are second-phase strata. A
#' pool whose occasions are read together in a period counts that period as one
#' occasion, since its weights do not fix each occasion's total.
#' @param unit The primary unit of each row.
#' @return A character vector, one per row.
#' @noRd
window_occasion_patterns <- function(df, unit, x) {
  label <- paste(df$.period, df$.subround)
  record <- sample_panel_record(x)
  collapsed <- sample_occasion(x)$collapsed
  if (length(collapsed) > 0L) {
    pairs <- grid_pairs(record$schedule)
    located <- record_pool_rows(
      make_group_key(df, record$key_vars),
      record$pools
    )
    for (part in collapsed) {
      at <- paste(pairs$period[part$occasions], pairs$subround[part$occasions])
      pooled <- unlist(lapply(located[part$pools], function(l) l$rows))
      rows <- intersect(which(label %in% at), pooled)
      label[rows] <- paste("period", pairs$period[part$occasions[[1L]]])
    }
  }
  pattern <- tapply(label, unit, function(l) {
    paste(sort(unique(l)), collapse = ", ")
  })
  unname(pattern[as.character(unit)])
}

#' The variance strata of a window's primary units
#'
#' The activation is a second phase whose strata are the quota blocks, and
#' within a block the quotas fix how many units share each set of occasions. A
#' primary unit's cell is its pool, block and set of occasions. A cell with one
#' unit is merged with the cell of the same occasions in the next block of its
#' pool, the adjacent strata of the collapsed-strata estimator. A cell that
#' still contains one unit falls back to the number of its occasions, which
#' keeps its weight multiplier. Where a primary unit spans several blocks, as a
#' retained primary unit does, the cell is its set of occasions only.
#' @param unit The primary unit of each row.
#' @return A character vector, one per row, crossed with the design's strata
#'   by the caller, with attribute `fallback` flagging the rows of units that
#'   fell back.
#' @noRd
window_variance_cells <- function(df, unit, x, call = caller_env()) {
  pattern <- window_occasion_patterns(df, unit, x)
  occasion <- paste(df$.period, df$.subround)
  visits <- stats::ave(occasion, unit, FUN = function(o) length(unique(o)))
  record <- sample_panel_record(x)
  located <- record_pool_rows(
    make_group_key(df, record$key_vars),
    record$pools,
    call = call
  )
  pool <- block <- rep(NA_integer_, nrow(df))
  for (p in seq_along(record$pools)) {
    rows <- located[[p]]$rows
    of_unit <- rep(
      seq_along(record$pools[[p]]$blocks),
      record$pools[[p]]$blocks
    )
    pool[rows] <- p
    block[rows] <- of_unit[located[[p]]$at]
  }
  spans <- tapply(paste(pool, block), unit, function(b) length(unique(b)))
  cell <- if (any(spans > 1L)) {
    pattern
  } else {
    unit_rows <- !duplicated(unit)
    group <- block
    for (key in unique(paste(pool, pattern)[unit_rows])) {
      at <- which(unit_rows & paste(pool, pattern) == key)
      sizes <- table(block[at])
      merged <- adjacent_groups(as.vector(sizes))
      group[at] <- merged[match(block[at], as.integer(names(sizes)))]
    }
    group <- group[which(unit_rows)][match(unit, unit[unit_rows])]
    paste(pool, group, pattern, sep = "|")
  }
  size <- stats::ave(seq_along(unit), cell, FUN = function(i) {
    length(unique(unit[i]))
  })
  lone <- size == 1L
  cell[lone] <- paste("visits", visits[lone])
  attr(cell, "fallback") <- lone
  cell
}

#' Join consecutive blocks until each group contains two units
#'
#' A short last group is merged with the one before it.
#' @param sizes The units of each block, in block order.
#' @return The group of each block.
#' @noRd
adjacent_groups <- function(sizes) {
  group <- integer(length(sizes))
  g <- 1L
  count <- 0L
  for (i in seq_along(sizes)) {
    group[[i]] <- g
    count <- count + sizes[[i]]
    if (count >= 2L && i < length(sizes)) {
      g <- g + 1L
      count <- 0L
    }
  }
  if (count < 2L && g > 1L) {
    group[group == g] <- g - 1L
  }
  group
}

#' Collapse the primary units left alone in their stratum by a window's split
#'
#' A unit alone in its stratum, in a design stratum that contains other
#' units, is alone because of the window's split. Such units are collapsed
#' into one stratum across the design strata. With their shared ratio
#' column, this is the ratio-adjusted collapsed-strata estimator for them. A
#' single such unit is merged into the stratum of its design stratum whose
#' units are active at the nearest number of occasions, the one with more
#' units on a tie. Certainty units and units of a census stratum are neither
#' collapsed nor merged.
#' @param drawn Whether each row's unit was drawn at random.
#' @return The new stratum label of each row, or `NULL` when no unit is
#'   collapsed.
#' @noRd
pool_window_lone <- function(df, vars, design_vars, unit, drawn) {
  stratum <- group_ids(df, vars)
  design_stratum <- if (length(design_vars) > 0L) {
    group_ids(df, design_vars)
  } else {
    rep(1L, nrow(df))
  }
  count_units <- function(by) {
    n <- tapply(unit, by, function(u) length(unique(u)))
    as.vector(n[as.character(by)])
  }
  lone <- drawn & count_units(stratum) == 1L & count_units(design_stratum) >= 2L
  label <- paste("stratum", stratum)
  if (length(unique(unit[lone])) >= 2L) {
    return(ifelse(lone, "lone", label))
  }
  if (!any(lone)) {
    return(NULL)
  }
  occasion <- paste(df$.period, df$.subround)
  visits <- stats::ave(seq_along(unit), unit, FUN = function(i) {
    length(unique(occasion[i]))
  })
  other <- drawn & !lone & design_stratum == design_stratum[lone][[1L]]
  if (!any(other)) {
    return(NULL)
  }
  near <- tapply(abs(visits[other] - visits[lone][[1L]]), stratum[other], min)
  size <- tapply(unit[other], stratum[other], function(u) length(unique(u)))
  # tapply orders by stratum id, which breaks the remaining ties.
  join <- names(near)[order(near, -size)][[1L]]
  label[lone] <- paste("stratum", join)
  label
}

#' The calibration that gives a window's merged strata ratio residuals
#'
#' A primary unit's window total has expectation m_i beta in its stratum,
#' where m_i is its activation multiplier, the sum of its occasion factors
#' over the number of occasions. Calibrating on each stratum's total of an
#' auxiliary that sums to m_i over the unit's rows, with variance
#' proportional to it, does not change the weights and makes the variance
#' use u_i - m_i ubar / mbar, the ratio-adjusted collapsed-strata estimator
#' (Hansen, Hurwitz and Madow 1953, Wolter 2007, section 2.5). For a row the
#' auxiliary is one over its master weight times the unit's rows at that
#' occasion. A stratum of one unit has no separate column, which would fit
#' it exactly. Such strata share one column, so `survey.lonely.psu` reads
#' them as residuals like the others.
#' @param weights `.sample_id` and `.weight` of the rows before activation:
#'   the master's, or on a master drawn occasion by occasion, the window's
#'   sources.
#' @param cells The window cell of each row (`empty_unit_stand_in()`).
#' @return `NULL` when no stratum requires it, otherwise the columns, formula,
#'   population totals and variances for [survey::calibrate()], and
#'   `stand_in`, the weights of empty units' rows during the calibration.
#' @noRd
window_ratio_spec <- function(svy, weights, cells = NULL) {
  df <- svy$variables
  master_weight <- weights$.weight[match(df$.sample_id, weights$.sample_id)]
  unit <- as.character(svy$cluster[, 1])
  stratum <- as.character(svy$strata[, 1])
  occasion <- paste(df$.period, df$.subround)
  known <- !is.na(master_weight) & master_weight > 0
  # A zero row of a unit with other rows has no share of the auxiliary.
  rows_at <- stats::ave(as.numeric(known), unit, occasion, FUN = sum)
  aux <- ifelse(known, 1 / (master_weight * rows_at), 0)
  units_in <- tapply(unit, stratum, function(u) length(unique(u)))
  alone <- as.vector(units_in[stratum]) < 2L
  group <- ifelse(alone, "\ralone", stratum)
  if (length(unique(unit[alone])) < 2L) {
    group[alone] <- NA_character_
  }
  stand_in <- empty_unit_stand_in(
    aux,
    stats::weights(svy),
    unit,
    known,
    group,
    cells %||% group
  )
  aux <- stand_in$aux
  groups <- unique(stats::na.omit(group))
  columns <- vapply(
    groups,
    function(g) {
      ifelse(!is.na(group) & group == g, aux, 0)
    },
    numeric(nrow(df))
  )
  columns <- columns[, colSums(abs(columns)) > 0, drop = FALSE]
  # Every unit in its own stratum or no stratum to adjust: nothing to do.
  if (ncol(columns) == 0L) {
    return(NULL)
  }
  prefix <- ".ratio"
  repeat {
    names <- paste0(prefix, "_", seq_len(ncol(columns)))
    if (!any(names %in% names(df))) {
      break
    }
    prefix <- paste0(prefix, "_")
  }
  colnames(columns) <- names
  list(
    columns = columns,
    formula = stats::as.formula(paste("~ 0 +", paste(names, collapse = " + "))),
    population = colSums(columns * (stats::weights(svy) + stand_in$weight)),
    variance = ifelse(aux > 0, aux, 1),
    stand_in = if (any(stand_in$weight > 0)) stand_in$weight
  )
}

#' Weights that let the ratio fit count an empty primary unit
#'
#' The zero row of an empty primary unit has no weight, so the calibration would
#' fit its stratum without it and give it no residual. Its window total is zero
#' regardless of its activation, and its multiplier is that of its cell, whose
#' units share its block and occasions. During the calibration only, its rows
#' have a weight that gives them that multiplier at the cell's mean auxiliary,
#' so the unit enters the ratio residuals with a zero total.
#' @param cell The window cell of each row, `NA` where the unit had no
#'   separate cell. Without another unit there, the row's ratio group is used.
#' @return `aux`, the auxiliary of every row, and `weight`, the weight of the
#'   empty units' rows during the calibration, 0 elsewhere.
#' @noRd
empty_unit_stand_in <- function(aux, weight, unit, known, group, cell) {
  stand_in <- numeric(length(aux))
  empty <- !as.logical(stats::ave(known, unit, FUN = any))
  if (!any(empty)) {
    return(list(aux = aux, weight = stand_in))
  }
  multiplier <- stats::ave(weight * aux, unit, FUN = sum)
  first <- !duplicated(unit) & !empty
  mean_by <- function(x, by, keep) {
    keep <- keep & !is.na(by)
    means <- tapply(x[keep], by[keep], mean)
    as.vector(means[by])
  }
  m <- mean_by(multiplier, cell, first)
  a <- mean_by(aux, cell, known)
  fall <- is.na(m)
  m[fall] <- mean_by(multiplier, group, first)[fall]
  a[fall] <- mean_by(aux, group, known)[fall]
  rows_of <- stats::ave(rep(1, length(aux)), unit, FUN = sum)
  fill <- empty & !is.na(m) & !is.na(group)
  aux[fill] <- a[fill]
  stand_in[fill] <- m[fill] / (a[fill] * rows_of[fill])
  list(aux = aux, weight = stand_in)
}

#' Calibrate a window's design, or its replicates, on the ratio columns
#'
#' The weights do not change, and the columns are dropped after the
#' calibration has stored what the variance requires. The rows of empty
#' units have their stand-in weight during the calibration and a weight of
#' zero after it, which in a replicate design of factors sets them to zero
#' in every replicate.
#' @noRd
apply_window_ratio <- function(design, ratio) {
  if (is_null(ratio)) {
    return(design)
  }
  call <- design$call
  rows <- which(ratio$stand_in %||% 0 > 0)
  # In a replicate design, these weights were applied before the replicates
  # were made.
  if (!inherits(design, "svyrep.design")) {
    design <- with_stand_in(design, ratio)
  }
  # Stand-ins mark primary units a lower stage found empty, and combined
  # weights come only from spliced census units, so the two never meet.
  if (length(rows) > 0L && isTRUE(design$combined.weights)) {
    abort_internal(
      "A window's replicate weights are combined around an empty primary
       unit, which the calibration does not handle."
    )
  }
  missing <- setdiff(colnames(ratio$columns), names(design$variables))
  design$variables <- cbind(
    design$variables,
    ratio$columns[, missing, drop = FALSE]
  )
  args <- list(
    design,
    ratio$formula,
    population = ratio$population,
    variance = ratio$variance
  )
  # `compress` states how the replicate weights are stored. They are not
  # compressed in a design spliced around certainty units.
  if (inherits(design, "svyrep.design")) {
    args$compress <- inherits(design$repweights, "repweights_compressed")
  }
  calibrated <- do.call(survey::calibrate, args)
  if (inherits(calibrated, "svyrep.design")) {
    calibrated$pweights[rows] <- 0
  } else {
    calibrated$prob[rows] <- Inf
    # A zero row without a stand-in would divide 0 by 0 in the linearized
    # variance. It is a zero row of the QR factor, so dividing by 1 is exact.
    last <- length(calibrated$postStrata)
    w <- calibrated$postStrata[[last]]$w
    calibrated$postStrata[[last]]$w[w == 0] <- 1
  }
  calibrated$variables[colnames(ratio$columns)] <- NULL
  calibrated$call <- call
  calibrated
}

#' Give empty units' rows their stand-in weights in a linearized design
#' @noRd
with_stand_in <- function(design, ratio) {
  rows <- which(ratio$stand_in %||% 0 > 0)
  design$prob[rows] <- 1 / ratio$stand_in[rows]
  design
}
