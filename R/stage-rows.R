#' Report units taken with probability 1 that the stage export reads as drawn
#' @noRd
inform_stage_certainty_drawn <- function(token, n_units, call = caller_env()) {
  inform_samplyr(
    c(
      "In {token}, {n_units} unit{?s} taken with probability 1
       {qty(n_units)}{?has/have} a single unit drawn below, and {?is/are}
       read as drawn.",
      "i" = "A stratum of one unit cannot estimate the variance below it, so
             the spread between the units of {qty(n_units)}{?its/their}
             pool stands in for it."
    ),
    class = "samplyr_message_stage_certainty_drawn",
    n_units = n_units,
    call = call
  )
}

#' Selected primary units left with no row in the export's rows
#'
#' A primary unit whose descendants were all empty has no row, so survey's
#' variance between primary units runs over the others: the unit's zero total
#' is lost, and with it both the spread and the count of units. Each
#' empty-parent record carries its parent's full ancestry, which names the
#' primary unit. `df` is the rows the export uses, its zero rows included.
#' @return The vanished units' keys as a data frame, or NULL.
#' @noRd
vanished_primary_units <- function(
  x,
  design = get_design(x),
  stages = get_stages_executed(x),
  df = as.data.frame(x)
) {
  records <- sample_empty_parents(x)
  vars <- design$stages[[stages[1]]]$clusters$vars
  if (length(records) == 0L || is_null(vars)) {
    return(NULL)
  }
  keys <- Filter(
    Negate(is_null),
    lapply(records, function(r) {
      if (all(vars %in% names(r$keys))) r$keys[vars]
    })
  )
  if (length(keys) == 0L) {
    return(NULL)
  }
  keys <- vctrs::vec_unique(vctrs::vec_rbind(!!!keys))
  gone <- keys[!vctrs::vec_in(keys, df[vars]), , drop = FALSE]
  if (nrow(gone) == 0L) NULL else gone
}

#' The empty-parent records of the realization this sample holds
#'
#' Recorded at execution whatever the frame digest, one per stage and
#' replicate. A sample holding one replicate keeps that replicate's.
#' @noRd
sample_empty_parents <- function(x) {
  records <- attr(x, "metadata")$empty_parents
  if (length(records) == 0L || !".replicate" %in% names(x)) {
    return(records)
  }
  # A replicate whose rows a settlement removed still names itself.
  reps <- union(unique(x$.replicate), extracted_replicate_id(x))
  Filter(function(r) is.na(r$replicate) || r$replicate %in% reps, records)
}

#' Refuse a record of empty units that keeps no rows
#'
#' Execution records the rows of every empty unit in the sample of the
#' stage above. An earlier build recorded only their keys, from which no
#' zero row can be built, and such a sample is executed again.
#' @noRd
check_empty_parent_rows <- function(x, call = caller_env()) {
  records <- sample_empty_parents(x)
  if (!any(vapply(records, function(r) is_null(r$rows), logical(1)))) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "This sample's record of its empty units was written by an earlier
       version of samplyr.",
      "x" = "It keeps the keys of those units and not their rows, so an
             export cannot represent them.",
      "i" = "Execute the design again from its frames."
    ),
    class = "samplyr_error_export_empty_psu",
    call = call
  )
}

#' Refuse an export that would drop an empty primary unit
#'
#' Reached by a route that does not add zero rows.
#' @noRd
check_export_primary_units <- function(
  x,
  design = get_design(x),
  stages = get_stages_executed(x),
  df = as.data.frame(x),
  call = caller_env()
) {
  check_empty_parent_rows(x, call = call)
  gone <- vanished_primary_units(x, design, stages, df)
  if (is_null(gone)) {
    return(invisible(NULL))
  }
  n <- nrow(gone)
  abort_samplyr(
    c(
      "{n} selected primary unit{?s} {?has/have} no row in this sample.",
      "x" = "{cli::qty(n)}{?Its/Their} descendants were all empty, so
             {.pkg survey} would compute the variance between primary units
             without {?it/them}. A unit with nothing eligible still counts,
             as a zero total, and leaving it out makes the variance too
             small, often zero.",
      "i" = "{cli::qty(n)}Unit{?s}: {format_pool_sample(format_key_preview(gone))}.",
      "i" = "Totals and means from {.field .weight} are right. This export
             does not represent an empty primary unit yet."
    ),
    class = "samplyr_error_export_empty_psu",
    n_units = n,
    call = call
  )
}

#' A sample's rows for export, with a zero row per unit found empty
#'
#' A selected unit whose later stage had nothing to sample has no row, and
#' survey learns its units from rows. A primary unit left with no row would
#' take its zero total out of the variance, so each of its empty units gets
#' a zero row instead, one per draw. `every_level` does the same for empty
#' units inside a primary unit that keeps rows, and for every unit whose
#' pools a random-size draw below left all empty, for RWYB. The row
#' carries the unit's values for the stages above, its frame variables
#' included, and below it a single unit taken whole, so it adds no variance
#' of its own. Its weight is 0, so it adds nothing to a total or a count,
#' and its analysis variables are `NA`. In a simulation of two strata of
#' five schools, two of them empty, the estimated variance went from 0.47
#' of the true one to 0.97 under simple random sampling.
#'
#' A zero row is a selected unit only down to its record's stage. From that
#' stage on it is a placeholder, no unit any stage selected, and the
#' `zero_from` attribute gives that stage for each row, `NA` for a row of
#' the sample, so a count of a stage's selections can leave them out.
#' @noRd
export_rows <- function(
  x,
  design = get_design(x),
  stages = get_stages_executed(x),
  every_level = FALSE,
  notify = TRUE,
  call = caller_env()
) {
  df <- as.data.frame(x)
  zero_from <- rep(NA_integer_, nrow(df))
  records <- if (every_level) {
    Filter(
      function(r) !is_null(r$rows) && r$stage <= max(stages),
      sample_empty_parents(x)
    )
  } else {
    export_empty_records(x, design, stages, vanished = TRUE)
  }
  if (length(records) > 0L) {
    zero <- lapply(records, function(r) empty_unit_rows(df, r, stages))
    df <- vctrs::vec_rbind(df, !!!zero)
    zero_from <- c(
      zero_from,
      unlist(lapply(records, function(r) {
        rep(as.integer(r$stage), nrow(r$rows))
      }))
    )
    if (notify) {
      warn_export_empty_units(records, design, call = call)
    }
  }
  if (every_level) {
    # Execution already said that the draw selected nothing.
    drawn <- add_draw_emptied_units(x, design, stages, df)
    zero_from <- c(zero_from, drawn$zero_from)
    df <- drawn$df
  }
  df <- mark_placeholder_wr_stages(df, zero_from, design, stages)
  check_export_primary_units(x, design, stages, df = df, call = call)
  attr(df, "zero_from") <- zero_from
  df
}

#' Mark a zero row's stages drawn with replacement as no draw
#'
#' A zero row takes the stages from its record's on as one unit taken
#' whole. A stage drawn with replacement reads that from `.certainty_k`
#' alone, which a stage without a certainty rule, as `srswr`, never wrote.
#' Its rows are then flagged `FALSE`, which they would read without the
#' column, and its placeholders `TRUE`.
#' @noRd
mark_placeholder_wr_stages <- function(df, zero_from, design, stages) {
  if (!any(!is.na(zero_from))) {
    return(df)
  }
  for (k in stages) {
    col <- stage_column("certainty", k)
    if (
      col %in%
        names(df) ||
        !identical(survey_stage_kind(design$stages[[k]]$draw_spec), "wr")
    ) {
      next
    }
    df[[col]] <- !is.na(zero_from) & zero_from <= k
  }
  df
}

#' Add a zero row for each unit a random-size draw below left with no row
#'
#' A unit whose pools at the next stage all selected nothing has no row,
#' and no row below it either. `empty_pools` keeps its rows in the sample of
#' the stage above, one per hit. Its estimated total is zero, as is the
#' usual estimate of the variance within it, which sums over sampled units,
#' so its zero row takes the stages below as a single unit taken whole, as
#' for a unit whose register was empty. A unit is lost only if no row
#' descends from it, a zero row of a deeper record included, so the records
#' are read from the deepest stage up and each against the rows added
#' before it. A unit whose later pools drew a child that a deeper stage
#' emptied in turn is kept by that child's row, with no placeholder of its
#' own.
#' @param df The rows the export holds so far, zero rows included.
#' @return A list of `df` with the zero rows added and `zero_from`, their
#'   records' stages.
#' @noRd
add_draw_emptied_units <- function(x, design, stages, df) {
  records <- attr(x, "metadata")$empty_pools
  if (".replicate" %in% names(x)) {
    reps <- union(unique(x$.replicate), extracted_replicate_id(x))
    records <- Filter(
      function(r) {
        is.na(r$replicate) || r$replicate %in% reps
      },
      records
    )
  }
  records <- Filter(
    function(r) {
      !is_null(r$rows) && r$stage >= 2L && r$stage <= max(stages)
    },
    records
  )
  order <- order(-vapply(records, function(r) as.integer(r$stage), 1L))
  zero_from <- integer(0)
  for (r in records[order]) {
    k <- r$stage
    parent <- intersect(
      c(
        collect_ancestor_strata_vars(design, k),
        collect_ancestor_cluster_vars(design, k),
        draw_columns(seq_len(k - 1L))
      ),
      intersect(names(r$rows), names(df))
    )
    if (length(parent) == 0L) {
      next
    }
    lost <- !vctrs::vec_in(r$rows[parent], df[parent])
    if (!any(lost)) {
      next
    }
    record <- list(
      stage = k,
      replicate = r$replicate,
      rows = vctrs::vec_slice(r$rows, lost),
      n = sum(lost)
    )
    df <- vctrs::vec_rbind(df, empty_unit_rows(df, record, stages))
    zero_from <- c(zero_from, rep(as.integer(k), sum(lost)))
  }
  list(df = df, zero_from = zero_from)
}

#' The records of empty units, cut to those whose primary unit has no row
#'
#' `vanished = TRUE` keeps the rows of units whose primary unit lost every
#' row, which the export turns into zero rows. `FALSE` keeps the others,
#' empty units inside a primary unit that still has rows. Those stay
#' without a row, since survey's calibration cannot take a row of weight 0
#' and a household with no eligible member is the common case.
#' @noRd
export_empty_records <- function(x, design, stages, vanished) {
  df <- as.data.frame(x)
  records <- Filter(
    function(r) r$stage <= max(stages),
    sample_empty_parents(x)
  )
  vars <- reserve_primary_vars(design, stages[1], df)
  if (length(vars) == 0L) {
    return(if (vanished) list() else records)
  }
  records <- lapply(records, function(r) {
    if (is_null(r$rows) || !all(vars %in% names(r$rows))) {
      return(if (vanished) NULL else r)
    }
    lost <- !vctrs::vec_in(r$rows[vars], df[vars])
    keep <- if (vanished) lost else !lost
    r$rows <- vctrs::vec_slice(r$rows, keep)
    r$n <- nrow(vctrs::vec_unique(r$rows[intersect(
      names(r$keys),
      names(r$rows)
    )]))
    if (nrow(r$rows) > 0L) r
  })
  Filter(Negate(is_null), records)
}

#' The zero rows of one record of empty units
#' @noRd
empty_unit_rows <- function(df, record, stages) {
  rows <- record$rows
  out <- vctrs::vec_init(df, nrow(rows))
  for (v in setdiff(intersect(names(rows), names(df)), ".sample_id")) {
    out[[v]] <- vctrs::vec_cast(rows[[v]], df[[v]])
  }
  set <- function(col, value) {
    if (col %in% names(out)) {
      out[[col]] <<- vctrs::vec_cast(rep(value, nrow(out)), df[[col]])
    }
  }
  for (j in stages[stages >= record$stage]) {
    set(stage_column("weight", j), 1)
    set(stage_column("fpc", j), 1)
    set(stage_column("certainty", j), TRUE)
    set(stage_column("draw", j), 1)
    set(stage_column("reserve", j), 0)
  }
  if (!is.na(record$replicate)) {
    set(".replicate", record$replicate)
  }
  set(".weight", 0)
  out
}

#' Say that an export added zero rows, unless every stage asked for silence
#' @noRd
warn_export_empty_units <- function(records, design, call = caller_env()) {
  loud <- Filter(
    function(r) {
      !identical(design$stages[[r$stage]]$draw_spec$on_empty, "silent")
    },
    records
  )
  if (length(loud) == 0L) {
    return(invisible(NULL))
  }
  stages <- vapply(loud, function(r) r$stage, integer(1))
  counts <- vapply(loud, function(r) nrow(r$rows), integer(1))
  by_stage <- tapply(counts, stages, sum)
  bullets <- vapply(
    names(by_stage),
    function(k) {
      k <- as.integer(k)
      n_k <- by_stage[[as.character(k)]]
      paste0(
        n_k,
        " unit",
        if (n_k > 1L) "s",
        " of ",
        stage_token(design, k - 1L),
        " with nothing at ",
        stage_token(design, k)
      )
    },
    character(1)
  )
  n <- sum(counts)
  warn_samplyr(
    c(
      "{n} selected unit{?s} had nothing to sample below {?it/them}, so the
       export adds a zero row for {?it/each}.",
      stats::setNames(bullets, rep("*", length(bullets))),
      "i" = "A zero row has weight 0, so totals and counts are unchanged,
             and it keeps its unit in the variance as a zero total.",
      "i" = "Its analysis variables hold {.code NA}, so estimates need
             {.code na.rm = TRUE}.",
      "i" = "{.code on_empty = \"silent\"} in {.fn draw} drops this
             warning."
    ),
    class = "samplyr_warning_export_empty_parent",
    n_empty = n,
    call = call
  )
}

#' Warn when a stage ran with selected parents that had nothing to sample
#'
#' Accepted with `on_empty`, such a parent contributes zero, so totals are
#' unbiased and so is every primary unit's total. It has no rows, though, so
#' survey's recursion computes the parent stage's within-unit variance
#' without it. That term matters only when first-stage sampling fractions
#' are large. The ultimate-cluster route avoids it. A primary unit left with
#' no row at all changes the variance between primary units instead, and is
#' exported as zero rows, which this leaves out. A stage drawn with
#' `on_empty = "silent"` is not named.
#' @noRd
warn_export_empty_parents <- function(
  x,
  design,
  id_stage_indices,
  call = caller_env()
) {
  records <- Filter(
    function(r) {
      !identical(design$stages[[r$stage]]$draw_spec$on_empty, "silent")
    },
    export_empty_records(x, design, get_stages_executed(x), vanished = FALSE)
  )
  if (length(records) == 0L || length(id_stage_indices) < 2L) {
    return(invisible(NULL))
  }
  stages <- sort(unique(vapply(records, function(r) r$stage, integer(1))))
  stages <- stages[(stages - 1L) %in% id_stage_indices[-1L]]
  for (stage_idx in stages) {
    n_empty <- sum(vapply(
      Filter(function(r) identical(r$stage, stage_idx), records),
      function(r) r$n,
      integer(1)
    ))
    token <- stage_token(design, stage_idx)
    parent <- stage_token(design, stage_idx - 1L)
    warn_samplyr(
      c(
        "In {token}, {n_empty} selected unit{?s} had nothing to sample, so
         {?it has/they have} no rows here.",
        "i" = "{cli::qty(n_empty)}Totals, and the total of every primary
               unit, are unaffected, since {?such a unit contributes/these
               units contribute} zero.",
        "i" = "{.pkg survey} computes the variance of {parent} without
               {cli::qty(n_empty)}{?it/them}, and a parent left with one
               unit reads to it as a lonely stratum at that stage.",
        "i" = "Both are within-unit terms, which matter only when
               first-stage sampling fractions are large. {.code
               options(survey.lonely.psu = \"adjust\")} treats a lonely
               parent conservatively."
      ),
      class = "samplyr_warning_export_empty_parent",
      stage = stage_idx,
      n_empty = n_empty,
      call = call
    )
  }
  invisible(NULL)
}

#' The columns that name a primary unit, each of its draws apart
#' @noRd
reserve_primary_vars <- function(design, stage, data) {
  vars <- design$stages[[stage]]$clusters$vars %||% character(0)
  if (length(vars) == 0L) {
    return(vars)
  }
  intersect(c(vars, stage_column("draw", stage)), names(data))
}
