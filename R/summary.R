#' Summarize a tbl_sample
#'
#' Produces a plain-text summary of a sample: one section per stage of the
#' design, with the stage's declarations and the figures of its realization,
#' followed by weight diagnostics.
#'
#' @param object A `tbl_sample` object produced by [execute()].
#' @param ... Must be empty.
#'
#' @return A `summary_tbl_sample` object, which prints the summary below
#'   and returns it invisibly. `format()` returns the printed lines. Its
#'   fields hold the figures the print shows: `n`, `stages`, `seed`,
#'   `weights` (mean, minimum, maximum and coefficient of variation of
#'   `.weight`), `design_effect` and `effective_n` (as [design_effect()] and
#'   [effective_n()] give them, `NA` while stages are still to draw),
#'   `certainty`, the units taken with
#'   certainty at each executed stage, and `single_unit_pools`, the pools of
#'   one unit each stage took whole. Such a unit is certain too, as
#'   `.certainty_k` records, but it is counted only in `single_unit_pools`,
#'   so a stage of unsegmented EAs does not read as large units taken for
#'   their size. `subrounds` is `NULL` unless the sample is split into
#'   [subrounds()]. It then holds `k` and a `pools` table with each pool's
#'   fewest and most units per subround (`min`, `max`). `variance_strata`
#'   is `NULL` unless a stage declares variance strata in [stratify_by()].
#'   It then has one row per such stage, with `stage`, `columns`,
#'   `n_groups` (the variance strata holding units drawn outside
#'   certainty), `n_pooled` (those that pool several design strata) and
#'   `n_strata_pooled` (the design strata they pool). `stages_summary` has
#'   one record per stage of the design, with the counts its section
#'   prints. Weight figures are `NULL` for an empty sample and for stacked
#'   replicates. `sample` is the summarized sample itself.
#'
#' @details
#' The first line is the title of the design, or `Sample summary`. The
#' second line counts the rows and gives the seed. The count is divided by
#' the size of the frame when the frame digest records a complete
#' denominator, the executed path has no with-replacement stage, and each
#' row is one unit. Under `frame_digest = "none"`, for stacked replicates
#' and for a window that visits a unit more than once, the count stands
#' alone. The line also gives the stages executed when the execution is
#' partial, and the number of replicates. When the later stages were drawn
#' one occasion at a time, it gives the seeds of the draws the rows come
#' from, such as `seeds 101 to 112` for the completed master. An occasion
#' shows the seed of the draw that took its units, and no seed when that
#' draw ran without one. A third line says when rows or values were edited
#' after selection.
#'
#' A sample split into [subrounds()] gets a `Subrounds` block. It gives `k`,
#' the strata that have the same number of units in every subround
#' (`even  10/13 strata`), the units per subround when they are even, and
#' the range of each uneven stratum (`uneven  Cascades 2 to 3`). This is the
#' table fieldwork is planned from, and an uneven stratum shows an
#' allocation that is not a multiple of the number of subrounds. While the
#' later stages are drawn one subround at a time, a `drawn` line says how
#' far they are.
#'
#' A materialized occasion, period or window describes itself in a block
#' that names it and counts the units its panels were assigned to
#' (`units  26/104 master units`), each once however many of the occasions
#' activate it. Its stage sections count the occasion's own units, with or
#' without a frame digest, since the digest records the master's draw. A
#' stage drawn for the occasion alone is read from the occasion's part of
#' the digest. The master's own summary describes its draw.
#'
#' Each stage section opens with the declarations of the stage, as
#' `print()` shows them for the design, with with-replacement and
#' approximate-probabilities qualifiers on the method. A count line
#' follows, such as `130/44,570 clusters in 13 strata`, and then the
#' figures of the realization:
#'
#' - `N_h`, `n_h` and `f_h`, as one value or as a range over the selection
#'   pools. `f_h` is a realized sampling fraction, not a unit-level
#'   inclusion probability for unequal-probability designs. A later stage
#'   says how many of the universe pools the realization reached
#'   (`in 8/24 pools`).
#' - `n_reserve` for a stage drawn with a reserve list, and `n_expected`
#'   for a random-size method.
#' - `certainty` and `single_unit_pools`, the counts the fields of the same
#'   name hold, `pooled` and `unpooled` for variance strata, and the scope
#'   of a later stage.
#' - a balance table for a balanced draw, the settlement of a reserve list
#'   once the response status is recorded, and the share of the units a
#'   recorded stage fielded ([units_not_fielded]).
#'
#' Per-pool detail (one row per parent-by-stratum pool and realization)
#' lives in [frame_summary()] with `detail = "pool"`. `N_h`, `n_h` and
#' `f_h` correspond to that table's `N`, `n_realized` and `take_rate`
#' columns, and `take_rate` is `n_realized / N`. Here `h` indexes the
#' displayed selection pools: strata at a first stratified stage and
#' parent-by-stratum pools at later stages. For a replicated execution, the
#' pool table has one row per `pool_id` and `replicate`.
#'
#' For a sample returned by [share_weights()], the rows are target units. A
#' `Weight share` block counts the clusters the links reach, and the
#' sections headed `Source stage k`, with the `certainty` and
#' `single_unit_pools` fields, describe the source sample the weights were
#' shared from. The second line and the weight figures describe the target
#' rows.
#'
#' The `Weights` block gives the mean, minimum, maximum, coefficient of
#' variation, Kish design effect and effective sample size, or the one
#' value when every weight is equal. `Kish DEFF` is the weighting loss
#' alone, as computed by [design_effect()] on the `.weight` column. Before
#' the last stage is drawn, the block leaves out `Kish DEFF` and `n_eff`,
#' since the final weights depend on the stages still to draw.
#' Clustering and stratification also move precision and are invisible in
#' the weights, so a design effect that reflects them needs
#' [as_svydesign()] and `survey::svymean(deff = TRUE)`.
#'
#' @examples
#' sample <- sampling_design() |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 300) |>
#'   execute(bfa_eas, seed = 42)
#'
#' summary(sample)
#'
#' @seealso [tbl_sum.tbl_sample()] for the compact print method,
#'   [frame_summary()] for per-pool allocation tables,
#'   [as_svydesign()] for exporting to the survey package
#'
#' @family diagnostics
#' @export
summary.tbl_sample <- function(object, ...) {
  rlang::check_dots_empty()
  design <- get_design(object)
  stages <- get_stages_executed(object)
  stage_sample <- summary_stage_sample(object)
  w <- object[[".weight"]]
  # A stack whose replicate ids are missing is read as one sample.
  ids_missing <- has_multiple_replicates(object) && anyNA(object$.replicate)
  replicated <- has_multiple_replicates(object) && !ids_missing
  weighted <- !is_null(w) && length(w) > 0L && !replicated
  # The final weights depend on the stages still to draw.
  final <- weighted && length(stages_to_draw(object)) == 0L
  structure(
    list(
      sample = object,
      n = nrow(object),
      stages = stages,
      seed = summary_seeds(object),
      weights = if (weighted) {
        list(
          mean = mean(w),
          min = min(w),
          max = max(w),
          cv = if (length(w) > 1L) stats::sd(w) / mean(w) else 0
        )
      },
      design_effect = if (final) {
        design_effect(weights = w)
      } else if (weighted) {
        NA_real_
      },
      effective_n = if (final) {
        effective_n(weights = w)
      } else if (weighted) {
        NA_real_
      },
      certainty = stats::setNames(
        vapply(
          stages,
          function(k) {
            summary_certainty_count(stage_sample, design, k)[["certainty"]]
          },
          integer(1)
        ),
        paste0("stage_", stages)
      ),
      single_unit_pools = stats::setNames(
        vapply(
          stages,
          function(k) {
            summary_certainty_count(stage_sample, design, k)[["single_unit"]]
          },
          integer(1)
        ),
        paste0("stage_", stages)
      ),
      subrounds = summary_subrounds(object),
      variance_strata = summary_variance_strata(stage_sample, design, stages),
      title = design$title,
      n_stages_total = length(design$stages),
      universe = if (replicated || rows_are_visits(object)) {
        NA_real_
      } else {
        summary_universe(object, stages)
      },
      replicates = summary_replicates(object, replicated),
      replicate_ids_missing = ids_missing,
      modifications = displayed_modifications(object),
      weights_status = summary_weights_status(object, replicated),
      occasion = summary_occasion(object),
      progress = occasion_draws_progress(object),
      weight_share = summary_weight_share(
        attr(object, "metadata")$weight_share
      ),
      stages_summary = summary_stages(object, design, stages, replicated)
    ),
    class = "summary_tbl_sample"
  )
}

#' @rdname summary.tbl_sample
#' @export
format.summary_tbl_sample <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  design <- get_design(x$sample)
  out <- c(
    fmt_anchor(x$title %||% "Sample summary", width = width),
    fmt_wrap_prose(summary_line_two(x), width = width),
    summary_modified_line(x$modifications, width),
    if (x$replicate_ids_missing) {
      fmt_wrap_prose(
        ".replicate has missing values, so the rows are read as one sample",
        width = width
      )
    }
  )
  blocks <- list(
    format_summary_subrounds(x$subrounds, x$progress, width),
    format_summary_occasion(x$occasion, if (is_null(x$subrounds)) x$progress),
    format_summary_weight_share(x$weight_share, width)
  )
  edited <- "rows" %in% x$modifications
  source <- !is_null(x$weight_share)
  for (st in x$stages_summary) {
    blocks <- c(
      blocks,
      list(format_summary_stage(st, design, width, edited, source))
    )
  }
  blocks <- c(blocks, list(format_summary_weights(x, width)))
  for (block in blocks) {
    if (length(block) > 0L) {
      out <- c(out, "", block)
    }
  }
  out
}

#' @rdname summary.tbl_sample
#' @param x A `summary_tbl_sample` object.
#' @export
print.summary_tbl_sample <- function(x, ...) {
  rlang::check_dots_empty()
  print_formatted(x)
}

#' The row count, with the universe when it is known, the stages when the
#' execution is partial, the replicates and the seed
#' @noRd
summary_line_two <- function(x) {
  rows <- if (is.na(x$universe)) {
    fmt_count(x$n)
  } else {
    paste0(fmt_count(x$n), "/", fmt_count(x$universe))
  }
  paste(
    c(
      paste(rows, if (x$n == 1L) "row" else "rows"),
      if (length(x$stages) < x$n_stages_total) {
        paste0("stages ", length(x$stages), "/", x$n_stages_total)
      },
      if (!is_null(x$replicates)) paste(x$replicates$n, "replicates"),
      if (length(x$seed) > 0L) format_seeds(x$seed)
    ),
    collapse = ", "
  )
}

#' Seeds as the summary prints them, with a run of three or more as a range
#' @noRd
format_seeds <- function(seeds) {
  if (length(seeds) == 1L) {
    return(paste("seed", seeds))
  }
  runs <- split(seeds, cumsum(c(1L, diff(seeds) != 1L)))
  parts <- vapply(
    runs,
    function(run) {
      if (length(run) >= 3L) {
        paste(run[[1L]], "to", run[[length(run)]])
      } else {
        paste(run, collapse = ", ")
      }
    },
    character(1)
  )
  paste("seeds", paste(parts, collapse = ", "))
}

#' The line that says a sample was edited after selection
#' @noRd
summary_modified_line <- function(mods, width) {
  if (length(mods) == 0L) {
    return(character(0))
  }
  what <- if (length(mods) == 1L) {
    mods
  } else {
    paste(
      paste(mods[-length(mods)], collapse = ", "),
      "and",
      mods[length(mods)]
    )
  }
  fmt_wrap_prose(paste(what, "were edited after selection"), width = width)
}

#' The `Subrounds` block: the units per subround of each pool, and how far
#' the later stages are drawn
#' @noRd
format_summary_subrounds <- function(split, progress, width, shown = 5L) {
  if (is_null(split)) {
    return(character(0))
  }
  pools <- split$pools
  span <- function(lo, hi) if (lo == hi) paste(lo) else paste(lo, "to", hi)
  even <- pools$min == pools$max
  entries <- list(list(label = "k", items = as.character(split$k)))
  if (nrow(pools) == 1L) {
    entries <- c(
      entries,
      list(list(
        label = "units",
        items = paste(span(pools$min, pools$max), "per subround")
      ))
    )
  } else {
    entries <- c(
      entries,
      list(list(
        label = "even",
        items = paste0(sum(even), "/", nrow(pools), " ", split$unit)
      ))
    )
    if (all(even)) {
      entries <- c(
        entries,
        list(list(
          label = "units",
          items = paste(span(min(pools$min), max(pools$max)), "per subround")
        ))
      )
    } else {
      uneven <- pools[!even, , drop = FALSE]
      ranges <- paste(uneven$pool, span_vec(uneven$min, uneven$max))
      if (length(ranges) > shown) {
        ranges <- c(
          ranges[seq_len(shown)],
          paste(length(ranges) - shown, "more")
        )
      }
      entries <- c(entries, list(list(label = "uneven", items = ranges)))
    }
  }
  if (!is_null(progress)) {
    entries <- c(entries, list(list(label = "drawn", items = progress)))
  }
  c("Subrounds", fmt_kv_block(entries, width = width))
}

#' @noRd
span_vec <- function(lo, hi) {
  ifelse(lo == hi, as.character(lo), paste(lo, "to", hi))
}

#' The `Occasion` block of a materialized occasion
#' @noRd
format_summary_occasion <- function(occasion, progress = NULL) {
  if (is_null(occasion) && is_null(progress)) {
    return(character(0))
  }
  entries <- list()
  if (!is_null(occasion)) {
    entries <- list(list(
      label = tolower(occasion$label),
      items = occasion$value
    ))
    if (!is.na(occasion$n_active)) {
      entries <- c(
        entries,
        list(list(
          label = "units",
          items = paste0(
            fmt_count(occasion$n_active),
            "/",
            fmt_count(occasion$n_master),
            " master units"
          )
        ))
      )
    }
  }
  if (!is_null(progress)) {
    entries <- c(entries, list(list(label = "drawn", items = progress)))
  }
  c(
    if (is_null(occasion)) "Occasions" else occasion$label,
    fmt_kv_block(entries)
  )
}

#' The `Weight share` block of a sample returned by `share_weights()`
#' @noRd
format_summary_weight_share <- function(ws, width) {
  if (is_null(ws)) {
    return(character(0))
  }
  links <- switch(
    ws$within_mode,
    cluster = ws$target_cluster,
    singleton = "one unit per cluster",
    extended = paste(ws$target_cluster, "(extended)")
  )
  reached <- paste0(
    ws$n_reached_clusters,
    "/",
    ws$n_target_clusters,
    " clusters reached"
  )
  coverage <- if (identical(ws$target_scope, "population")) {
    paste0(
      ws$n_target_clusters - ws$n_orphan_clusters,
      "/",
      ws$n_target_clusters,
      " clusters reachable"
    )
  } else {
    "not established"
  }
  entries <- list(
    list(label = "links", items = c(links, reached)),
    list(label = "coverage", items = coverage)
  )
  if (ws$n_unlinked_units > 0) {
    entries <- c(
      entries,
      list(list(
        label = "unlinked",
        items = paste(
          ws$n_unlinked_units,
          if (ws$n_unlinked_units == 1L) "unit carries" else "units carry",
          "the weight of its cluster"
        )
      ))
    )
  }
  c("Weight share", fmt_kv_block(entries, width = width))
}

#' The block of one stage: its heading, its verb lines without the
#' requested sizes, a count line and the stacked figures
#' @noRd
format_summary_stage <- function(st, design, width, edited, source) {
  heading <- stage_heading_lines(
    st$label,
    st$stage,
    width,
    prefix = if (source) "Source stage" else "Stage",
    meta = if (identical(st$state, "not_drawn")) "not drawn"
  )
  if (identical(st$state, "not_drawn")) {
    return(heading)
  }
  r <- st$realization
  figures <- c(
    summary_figures(r),
    summary_stage_facts(st)
  )
  verbs <- design_stage_entries(design, st$stage, sizes = FALSE)
  figure_w <- if (length(figures) > 0L) {
    max(fmt_display_width(vapply(figures, `[[`, "", "label"))) + 2L
  } else {
    0L
  }
  count <- summary_count_line(r, edited)
  c(
    heading,
    fmt_kv_block(
      verbs,
      label_width = max(design_verb_width, figure_w),
      width = width
    ),
    if (length(count) > 0L) fmt_wrap_prose(count, indent = 2L, width = width),
    fmt_kv_block(figures, label_width = figure_w, width = width),
    format_balance_table(r$diagnostics$balance, width),
    format_settlement(st$reserve_settlement, width),
    format_dispositions(st$dispositions, width)
  )
}

#' The count line of a stage: the units taken over the units of their
#' pools, the unit, and the pools they fall in
#' @noRd
summary_count_line <- function(r, edited = FALSE) {
  if (isTRUE(r$unreached)) {
    return("no units, an earlier stage selected none")
  }
  if (isTRUE(r$empty)) {
    return("no units, every parent is empty")
  }
  if (isTRUE(r$drew_none)) {
    return("no units, the draw selected none")
  }
  if (!isTRUE(r$available %||% TRUE)) {
    return("no figures, the .fpc column of this stage is missing")
  }
  plural <- function(n, one, many) if (isTRUE(n == 1)) one else many
  unit_noun <- function(n) {
    if (isTRUE(r$is_wr)) {
      plural(n, "draw", "draws")
    } else if (identical(r$unit_level, "cluster")) {
      plural(n, "cluster", "clusters")
    } else {
      plural(n, "unit", "units")
    }
  }
  if (identical(r$source, "fpc") && r$is_wr) {
    n <- r$n_selected
    noun <- switch(
      r$count_label,
      draws = plural(n, "draw", "draws"),
      "selected clusters" = plural(n, "cluster", "clusters"),
      plural(n, "unit", "units")
    )
    qualifier <- if (is_null(r$replicate)) {
      "(no FPC)"
    } else {
      paste0("(no FPC, replicate ", r$replicate, ")")
    }
    return(paste(fmt_count(n), noun, qualifier))
  }
  if (isTRUE(r$varies)) {
    taken <- paste(summary_range(r$n_by_replicate, fmt_count), unit_noun(2))
  } else {
    n <- sum(r$n)
    total <- sum(r$N)
    taken <- if (!is_null(r$n_reserve)) {
      n_res <- sum(r$n_reserve)
      paste(
        if (!isTRUE(r$is_wr) && !is.na(total)) {
          paste0(fmt_count(n), "/", fmt_count(total), " ", unit_noun(total))
        } else {
          paste(fmt_count(n), unit_noun(n))
        },
        "and",
        fmt_count(n_res),
        plural(n_res, "reserve", "reserves")
      )
    } else if (!isTRUE(r$is_wr) && !is.na(total)) {
      paste0(fmt_count(n), "/", fmt_count(total), " ", unit_noun(total))
    } else {
      paste(fmt_count(n), unit_noun(n))
    }
  }
  pools <- if (!r$single) {
    noun <- if (identical(r$noun, "strata")) {
      plural(r$n_pools, "stratum", "strata")
    } else {
      plural(r$n_pools, "pool", "pools")
    }
    count <- if (isTRUE(r$any_resolved)) {
      paste0(fmt_count(r$n_pools), "/", fmt_count(r$n_universe_pools))
    } else {
      fmt_count(r$n_pools)
    }
    paste("in", count, noun)
  }
  paste(
    c(
      taken,
      if (isTRUE(r$varies)) "across replicates",
      pools,
      if (r$single && isTRUE(r$is_wr)) "(no FPC)",
      if (isTRUE(r$per_replicate)) "(per replicate)",
      if (!is_null(r$replicate)) paste0("(replicate ", r$replicate, ")"),
      if (edited && identical(r$source, "fpc")) "(from the edited rows)"
    ),
    collapse = " "
  )
}

#' The stacked figures of a stage with several pools: `N_h`, `n_h`,
#' `n_reserve`, `f_h`, and `n_expected` for a random-size method
#' @noRd
summary_figures <- function(r) {
  if (!isTRUE(r$available %||% TRUE) || identical(r$source, "fpc") && r$is_wr) {
    return(list())
  }
  if (isTRUE(r$is_wr) && r$single) {
    return(list())
  }
  entry <- function(label, items) list(list(label = label, items = items))
  out <- list()
  if (!r$single) {
    out <- c(
      out,
      entry(
        "N_h",
        paste0(
          summary_range(r$N, fmt_count),
          if (!is_null(r$listed)) {
            paste0(" of ", summary_range(r$listed, fmt_count), " listed")
          }
        )
      ),
      entry(
        "n_h",
        paste0(
          summary_range(r$n, fmt_count),
          if (isTRUE(r$varies)) " across replicates",
          if (isTRUE(r$is_wr)) " (draws, no FPC)"
        )
      ),
      if (!is_null(r$n_reserve)) {
        entry("n_reserve", summary_range(r$n_reserve, fmt_count))
      },
      if (!is_null(r$f)) {
        entry(
          "f_h",
          paste0(
            summary_range(r$f, fmt_rate),
            if (!is_null(r$f_listed)) {
              paste0(
                " of eligible, ",
                summary_range(r$f_listed, fmt_rate),
                " of listed"
              )
            }
          )
        )
      }
    )
  }
  if (!is_null(r$n_expected)) {
    out <- c(out, entry("n_expected", format(round(r$n_expected, 1))))
  }
  out
}

#' The facts of a stage beside its sizes: certainty, scope, variance
#' strata, empty parents, count bounds and duplicate coordinates
#' @noRd
summary_stage_facts <- function(st) {
  r <- st$realization
  entry <- function(label, items) list(list(label = label, items = items))
  unit <- if (identical(r$unit_level, "cluster")) "cluster" else "unit"
  counted <- function(n, one, many = paste0(one, "s")) {
    paste(n, if (n == 1L) one else many)
  }
  cert <- st$certainty
  vs <- st$variance_strata
  diags <- r$diagnostics
  scope <- if (identical(r$source, "digest") && !isTRUE(r$any_resolved)) {
    if (identical(r$scope, "eligible")) {
      "eligible units under realized parents"
    } else if (!identical(r$scope, "universe") && !r$single) {
      r$scope
    }
  }
  c(
    if (cert[["certainty"]] > 0L) {
      entry("certainty", counted(cert[["certainty"]], unit))
    },
    if (cert[["single_unit"]] > 0L) {
      entry("single_unit_pools", counted(cert[["single_unit"]], "pool"))
    },
    if (!is_null(scope)) entry("scope", scope),
    if (!is_null(vs)) {
      alone <- vs$n_groups - vs$n_pooled
      c(
        if (vs$n_pooled > 0L) {
          entry(
            "pooled",
            paste(
              counted(vs$n_strata_pooled, "stratum", "strata"),
              "in",
              counted(vs$n_pooled, "group")
            )
          )
        },
        if (alone > 0L) {
          entry("unpooled", counted(alone, "stratum", "strata"))
        }
      )
    },
    if (!is_null(st$empty_parents)) {
      empty <- st$empty_parents
      entry(
        "on_empty",
        if (empty$replicated) {
          paste(
            summary_range(empty$counts),
            "empty parents in each replicate that had any"
          )
        } else {
          counted(sum(empty$counts), "empty parent")
        }
      )
    },
    if (!is_null(diags$bounds)) {
      entry(
        "bounds",
        paste0(
          diags$bounds[["satisfied"]],
          "/",
          diags$bounds[["levels"]],
          " levels satisfied"
        )
      )
    },
    if (isTRUE(diags$spatial$n_duplicate_coordinates > 0)) {
      entry(
        "spread",
        counted(diags$spatial$n_duplicate_coordinates, "duplicate coordinate")
      )
    }
  )
}

#' The aggregate balance of a balanced stage, by term
#' @noRd
format_balance_table <- function(agg, width) {
  if (is_null(agg) || nrow(agg) == 0L) {
    return(character(0))
  }
  num <- function(v) {
    vapply(
      signif(v, 6),
      function(x) format(x, scientific = FALSE),
      character(1)
    )
  }
  tbl <- data.frame(
    balance = agg$term,
    target = num(agg$target),
    `HT estimate` = num(agg$realized),
    residual = sprintf("%+.4g", agg$residual),
    check.names = FALSE
  )
  c(
    "",
    fmt_table(
      tbl,
      align = c("left", "right", "right", "right"),
      width = width
    )
  )
}

#' The settlement of a reserve stage: counts per pool, the pools by
#' outcome, and the realized rates as svyplan names them
#' @noRd
format_settlement <- function(s, width) {
  if (is_null(s)) {
    return(character(0))
  }
  counts <- data.frame(
    settled = names(s$counts),
    min = vapply(s$counts, function(v) fmt_count(min(v, na.rm = TRUE)), ""),
    max = vapply(s$counts, function(v) fmt_count(max(v, na.rm = TRUE)), "")
  )
  pools <- paste0(
    "/",
    fmt_count(s$n_pools),
    if (s$n_pools == 1) " pool" else " pools"
  )
  outcome <- lapply(names(s$flags), function(nm) {
    list(label = nm, items = paste0(fmt_count(s$flags[[nm]]), pools))
  })
  outcome <- c(
    outcome,
    list(list(
      label = "dropped",
      items = paste(
        fmt_count(s$dropped),
        if (s$dropped == 1) "unit" else "units",
        "released after the stop"
      )
    )),
    if (!is_null(s$assumed)) {
      list(list(
        label = "assumed",
        items = c(
          if (s$assumed[["strata"]] == 1) {
            "1 pool from the rate of its strata"
          } else {
            paste(s$assumed[["strata"]], "pools from the rate of their strata")
          },
          paste(s$assumed[["all"]], "from the pool size")
        )
      ))
    }
  )
  rate <- function(v) formatC(v, format = "f", digits = 3)
  rates <- as.data.frame(as.list(rate(s$rates)))
  c(
    "",
    fmt_table(counts, align = c("left", "right", "right"), width = width),
    "",
    fmt_kv_block(outcome, width = width),
    "",
    fmt_table(
      rates,
      align = rep("right", ncol(rates)),
      width = width,
      record_header = FALSE
    )
  )
}

#' The `Weights` block: a one-row table, the bare number when every weight
#' is equal, or the reason no diagnostics are given
#' @noRd
format_summary_weights <- function(x, width) {
  status <- x$weights_status
  if (identical(status, "absent")) {
    return(character(0))
  }
  body <- switch(
    status,
    empty = "  none, the sample is empty",
    replicated = fmt_wrap_items(
      c(
        "not computed for stacked replicates, filter to one with",
        paste0("filter(.replicate == ", x$replicates$first, ")")
      ),
      width = width,
      sep = " "
    ),
    available = {
      w <- x$weights
      partial <- any(vapply(
        x$stages_summary,
        function(st) identical(st$state, "not_drawn"),
        logical(1)
      ))
      if (weights_equal(w$min, w$max)) {
        paste0("  ", fmt_sig3(w$mean))
      } else {
        figures <- data.frame(
          mean = fmt_sig3(w$mean),
          min = fmt_sig3(w$min),
          max = fmt_sig3(w$max),
          CV = format(round(w$cv, 2)),
          `Kish DEFF` = format(round(x$design_effect, 2)),
          n_eff = fmt_count(round(x$effective_n)),
          check.names = FALSE
        )
        # The final weights depend on the stages still to draw.
        if (partial) {
          figures <- figures[1:4]
        }
        c(
          fmt_table(
            figures,
            align = rep("right", ncol(figures)),
            width = width,
            record_header = FALSE
          ),
          if (partial) "  Kish DEFF and n_eff once every stage is drawn"
        )
      }
    }
  )
  c("Weights", body)
}

#' Whether the smallest and largest weight are the same number
#' @noRd
weights_equal <- function(min, max) {
  isTRUE(all.equal(min, max, tolerance = 1e-12))
}

#' Declared variance strata of the executed stages, counted on the sample
#'
#' One row per stage that declares them: the groups holding units drawn
#' outside certainty, the groups that pool several design strata, and the
#' design strata those pool. `NULL` when no stage declares any.
#' @noRd
summary_variance_strata <- function(sample, design, stages) {
  df <- as.data.frame(sample)
  rows <- lapply(stages, function(k) {
    spec <- design$stages[[k]]
    cols <- spec$strata$variance_strata
    if (is_null(cols) || !all(cols %in% names(df))) {
      return(NULL)
    }
    v <- stage_variance_strata(df, design, k)
    drawn <- !(v$certain %||% rep(FALSE, nrow(df)))
    # A label names a group within its parent unit.
    parent <- vctrs::new_data_frame(list(
      .parent = variance_parent_ids(df, design, k)
    ))
    group <- vctrs::vec_group_id(vctrs::vec_cbind(parent, df[cols]))
    pooled <- vctrs::vec_group_id(vctrs::vec_cbind(parent, df[v$design]))
    data.frame(
      stage = k,
      columns = paste(cols, collapse = ", "),
      n_groups = length(unique(group[drawn])),
      n_pooled = length(unique(group[v$collapsed])),
      n_strata_pooled = length(unique(pooled[v$collapsed]))
    )
  })
  rows <- Filter(Negate(is_null), rows)
  if (length(rows) == 0L) {
    return(NULL)
  }
  do.call(rbind, rows)
}

#' The seeds a summary shows
#'
#' Rows drawn one occasion at a time show the seeds of the draws they come from,
#' and none when one of those draws had none. Other samples show their
#' seed.
#' @noRd
summary_seeds <- function(object) {
  attr(object, "metadata")$draw_seeds %||% attr(object, "seed")
}

#' A frame digest, or `NULL` when there is none or it was invalidated
#' @noRd
summary_valid_digest <- function(object) {
  digest <- get_frame_digest(object)
  if (!is_null(digest) && identical(digest$status, "invalidated")) {
    return(NULL)
  }
  digest
}

#' The units of the frame, when the digest records a complete denominator
#' and the executed path has no with-replacement stage
#'
#' The summary leaves it out for stacked replicates, whose rows hold several
#' samples of the one frame.
#' @noRd
summary_universe <- function(object, stages) {
  digest <- summary_valid_digest(object)
  if (
    is_null(digest) ||
      length(digest$stages) < length(stages) ||
      digest_path_has_expected_hits(digest, stages)
  ) {
    return(NA_real_)
  }
  digest_universe_units(digest)
}

#' The replicates of a stacked sample, `NULL` for a single sample
#' @noRd
summary_replicates <- function(object, replicated) {
  if (!replicated) {
    return(NULL)
  }
  n <- n_replicates(object)
  list(
    n = n,
    n_per_replicate = nrow(object) %/% n,
    first = if (nrow(object) > 0L) min(object$.replicate)
  )
}

#' Whether weight diagnostics exist, and why not when they do not
#'
#' One of `"available"`, `"empty"`, `"replicated"` and `"absent"`, the last
#' for a sample without a `.weight` column.
#' @noRd
summary_weights_status <- function(object, replicated) {
  if (!".weight" %in% names(object)) {
    "absent"
  } else if (nrow(object) == 0L) {
    "empty"
  } else if (replicated) {
    "replicated"
  } else {
    "available"
  }
}

#' The occasion a materialized sample holds, and its share of the master
#'
#' The units are those the panels were assigned to, counted once however
#' many of the occasions activate them. `n_active` and `n_master` are `NA`
#' when the sample lacks the key columns.
#' @noRd
summary_occasion <- function(object) {
  head <- panel_header_line(object)
  if (is_null(sample_occasion(object)) || is_null(head)) {
    return(NULL)
  }
  out <- list(
    label = names(head)[1],
    value = head[[1]],
    n_active = NA_integer_,
    n_master = NA_integer_
  )
  record <- sample_panel_record(object)
  key_vars <- as.character(record$key_vars)
  if (length(key_vars) > 0L && all(key_vars %in% names(object))) {
    out$n_master <- sum(vapply(
      record$pools,
      function(p) length(p$keys),
      integer(1)
    ))
    out$n_active <- nrow(vctrs::vec_unique(as.data.frame(object)[key_vars]))
  }
  out
}

#' Whether the rows of a window are visits, so a unit can appear twice
#' @noRd
rows_are_visits <- function(object) {
  occasion <- sample_occasion(object)
  !is_null(occasion) &&
    length(occasion$occasion) > 1L &&
    is_null(occasion$collapsed)
}

#' The weight-share record of a transformed sample, as counts
#' @noRd
summary_weight_share <- function(share) {
  if (is_null(share)) {
    return(NULL)
  }
  cov <- share$coverage
  list(
    n_source_rows = nrow(share$source_sample),
    within_mode = share$within_mode,
    target_cluster = share$target_cluster,
    n_reached_clusters = cov$n_reached_clusters,
    n_target_clusters = cov$n_target_clusters,
    n_unlinked_units = cov$n_unlinked_units,
    target_scope = cov$target_scope,
    n_orphan_clusters = length(cov$orphan_clusters)
  )
}

#' One record per stage of the design, in stage order
#'
#' A stage that was not executed has `state = "not_drawn"` and no figures.
#' An executed stage holds its realization, read from the digest when it
#' records the stage and from the `.fpc_k` columns otherwise, with its
#' variance strata, certainty counts, empty parents and reserve settlement.
#' @noRd
summary_stages <- function(object, design, stages, replicated) {
  metadata <- attr(object, "metadata")
  stage_sample <- summary_stage_sample(object)
  digest <- if (is_null(metadata$weight_share)) {
    summary_valid_digest(object)
  } else {
    summary_valid_digest(stage_sample)
  }
  # An occasion's digest describes the master for the stages it drew.
  occasion <- sample_occasion(stage_sample)
  is_occasion <- !is_null(occasion)
  if (is_occasion && !is_null(digest)) {
    master_stages <- occasion$master_stages %||% stages
    digest$stages <- Filter(
      function(s) !s$stage_id %in% master_stages,
      digest$stages
    )
  }
  # The first replicate with rows. A stack of empty replicates has none.
  for_alloc <- if (replicated && nrow(stage_sample) > 0L) {
    stage_sample[stage_sample$.replicate == min(stage_sample$.replicate), ]
  } else {
    stage_sample
  }
  # A window repeats a unit once per occasion it is active.
  if (is_occasion && ".sample_id" %in% names(for_alloc)) {
    for_alloc <- for_alloc[!duplicated(for_alloc$.sample_id), , drop = FALSE]
  }
  digest_stage_ids <- if (!is_null(digest)) {
    vapply(digest$stages, function(s) s$stage_id, integer(1))
  } else {
    integer(0)
  }
  # The units of empty parents have no row, but their records keep the rows.
  held <- if (!replicated && !is_occasion) summary_held_rows(stage_sample)
  # A sample of no rows reads the stages above from the sample it emptied.
  parents <- if (!replicated) summary_parent_sample(stage_sample)
  above <- if (!is_null(parents)) {
    summary_stages(parents, design, get_stages_executed(parents), FALSE)
  }

  lapply(seq_along(design$stages), function(k) {
    spec <- design$stages[[k]]
    if (!k %in% stages) {
      return(list(stage = k, label = spec$label, state = "not_drawn"))
    }
    if (!is_null(above) && k %in% get_stages_executed(parents)) {
      return(above[[k]])
    }
    dpos <- match(k, digest_stage_ids)
    realization <- if (!is.na(dpos)) {
      summary_digest_realization(
        digest$stages[[dpos]],
        is_replicated = replicated,
        random_size = is_random_size_method(spec$draw_spec),
        replicate_ids = if (replicated) names(metadata$replicate_rows)
      )
    } else {
      summary_fallback_realization(
        summary_with_held_rows(for_alloc, held, k, design),
        design,
        spec,
        k,
        replicate = if (replicated && nrow(for_alloc) > 0L) {
          min(for_alloc$.replicate)
        }
      )
    }
    if (!is_null(parents) && is.na(dpos)) {
      realization <- list(
        source = "fpc",
        available = FALSE,
        empty = attr(parents, "parents_empty"),
        drew_none = !attr(parents, "parents_empty"),
        unreached = k > attr(parents, "emptied_at")
      )
    }
    list(
      stage = k,
      label = spec$label,
      state = "drawn",
      realization = realization,
      variance_strata = summary_variance_strata(for_alloc, design, k),
      certainty = summary_certainty_count(for_alloc, design, k),
      empty_parents = summary_empty_parent_counts(
        attr(stage_sample, "metadata")$empty_parents,
        k
      ),
      reserve_settlement = summary_settlement(
        sample_reserve_settlement(object),
        k
      ),
      dispositions = summary_dispositions(
        sample_dispositions(object)[[as.character(k)]]
      )
    )
  })
}

#' The recorded units of a stage, as counts and realized rates
#'
#' `NULL` unless the stage was recorded. The rate of a pool is its fielded
#' units over its units that were not found ineligible, under the name of the
#' svyplan argument for that stage, and `short` lists the pools left with
#' fewer than two fielded units.
#' @noRd
summary_dispositions <- function(record) {
  if (is_null(record)) {
    return(NULL)
  }
  counts <- record$pools$counts
  keys <- record$pools$keys
  labels <- if (ncol(keys) > 0L) {
    do.call(
      paste,
      c(
        lapply(names(keys), function(v) paste0(v, " = ", keys[[v]])),
        sep = ", "
      )
    )
  } else {
    rep("the whole frame", nrow(counts))
  }
  eligible <- counts$n_worked + counts$n_nonworked + counts$n_unknown
  total <- function(v) sum(counts[[v]])
  per_pool <- tibble::tibble(
    pool = labels,
    rate = ifelse(eligible > 0, counts$n_worked / eligible, NA_real_)
  )
  list(
    stage = record$stage,
    n_pools = nrow(counts),
    totals = c(
      fielded = total("n_worked"),
      "not fielded" = total("n_nonworked"),
      unknown = total("n_unknown"),
      ineligible = total("n_ineligible")
    ),
    rate = if (sum(eligible) > 0) {
      total("n_worked") / sum(eligible)
    } else {
      NA_real_
    },
    pools = per_pool,
    short = labels[counts$n_worked < 2L]
  )
}

#' The recorded units of a stage, as printed by the summary
#' @noRd
format_dispositions <- function(s, width) {
  if (is_null(s)) {
    return(character(0))
  }
  totals <- paste(fmt_count(s$totals), names(s$totals))
  rate_name <- paste0("resp_rate_", s$stage)
  shown <- utils::head(s$short, 5L)
  more <- length(s$short) - length(shown)
  items <- list(
    list(label = "recorded", items = totals),
    list(
      label = rate_name,
      items = if (is.na(s$rate)) {
        "no eligible unit"
      } else {
        formatC(s$rate, format = "f", digits = 3)
      }
    ),
    list(
      label = "pools",
      items = if (length(s$short) == 0L) {
        "none with fewer than 2 fielded units"
      } else {
        c(
          paste0(
            fmt_count(length(s$short)),
            "/",
            fmt_count(s$n_pools),
            if (s$n_pools == 1) " pool" else " pools",
            " with fewer than 2 fielded units"
          ),
          shown,
          if (more > 0L) paste("and", more, "more")
        )
      }
    )
  )
  c("", fmt_kv_block(items, width = width))
}

#' The settlement of a reserve stage, as pool counts and realized rates
#'
#' `NULL` unless `stage_idx` is the settled stage. The count vectors hold one
#' value per pool.
#' @noRd
summary_settlement <- function(settlement, stage_idx) {
  if (is_null(settlement) || !identical(settlement$stage, stage_idx)) {
    return(NULL)
  }
  pools <- settlement$pools
  counts <- c(
    listed = "n_listed",
    worked = "n_attempted",
    eligible = "n_eligible",
    unknown = "n_unknown",
    respondents = "n_respondents"
  )
  flags <- c(
    "ran out" = "ran_out",
    "stopped early" = "under_released",
    "released too many" = "over_released",
    "ended with no respondent" = "no_respondent"
  )
  rule <- pools$eligible_rule
  list(
    n_pools = nrow(pools),
    counts = lapply(counts, function(v) pools[[v]]),
    flags = vapply(flags, function(v) sum(pools[[v]]), numeric(1)),
    dropped = sum(pools$dropped),
    assumed = if (!is_null(rule) && any(rule != "resolved")) {
      c(strata = sum(rule == "strata"), all = sum(rule == "all"))
    },
    rates = reserve_realized_rates(pools)
  )
}

#' The realized rates of a settlement, as svyplan names them
#'
#' Pooled ratios of totals over the pools, which the stop rule leaves
#' consistent. Unknowns are allocated by the share of resolved units found
#' eligible (AAPOR's e), or counted as eligible when none resolved, as the
#' weights do. `resp_rate` is then RR4, and the two rates multiply to the
#' respondents per attempted unit.
#'
#' `completes_sd` is the spread of that share between pools, net of each
#' pool's sampling noise. A pool's share is (r - s) / (k - s), unbiased
#' under the stop rule, with variance estimated by p (1 - p) / (k - s - 1).
#' The between-pool variance is their spread minus the mean of those
#' variances, floored at 0. Pools with fewer than 2 units beyond the stop
#' are left out.
#' @noRd
reserve_realized_rates <- function(pools) {
  attempted <- sum(pools$n_attempted)
  resolved <- sum(pools$n_eligible) + sum(pools$n_ineligible)
  e <- if (resolved > 0) sum(pools$n_eligible) / resolved else 1
  eligible <- e * attempted
  respondents <- sum(pools$n_respondents)
  worked <- pools$n_attempted - pools$stopped
  ok <- worked >= 2L
  share <- (pools$n_respondents - pools$stopped)[ok] / worked[ok]
  noise <- share * (1 - share) / (worked[ok] - 1)
  completes_sd <- if (sum(ok) >= 2L) {
    sqrt(max(0, stats::var(share) - mean(noise)))
  } else {
    NA_real_
  }
  c(
    eligibility_rate = e,
    resp_rate = if (eligible > 0) respondents / eligible else NA_real_,
    completes = respondents / attempted,
    completes_sd = completes_sd
  )
}

#' Units per subround in each pool of a subrounds sample
#'
#' `NULL` unless the sample is split into `subrounds()`, and for a
#' materialized occasion, which holds one subround only. A pool is a stratum
#' of the assignment stage, within its parent below the first stage.
#' @noRd
summary_subrounds <- function(object) {
  record <- sample_panel_record(object)
  if (
    is_null(record) ||
      !identical(record$certainty, "assigned") ||
      !is_null(sample_occasion(object)) ||
      !".panel" %in% names(object)
  ) {
    return(NULL)
  }
  k <- as.integer(record$panels)
  key_vars <- as.character(record$key_vars)
  pool_vars <- as.character(record$pool_vars %||% character(0))
  units <- as.data.frame(object)
  units <- units[!duplicated(units[key_vars]), , drop = FALSE]
  pool <- if (length(pool_vars) == 0L) {
    rep("", nrow(units))
  } else {
    make_group_key(units, pool_vars)
  }
  first <- !duplicated(pool)
  label <- if (length(pool_vars) == 0L) {
    ""
  } else {
    apply(units[first, pool_vars, drop = FALSE], 1L, function(v) {
      paste(trimws(as.character(v)), collapse = " > ")
    })
  }
  counts <- lapply(
    split(units$.panel, factor(pool, unique(pool))),
    function(p) tabulate(p, k)
  )
  list(
    k = k,
    pools = data.frame(
      pool = unname(label),
      min = vapply(counts, min, integer(1)),
      max = vapply(counts, max, integer(1)),
      row.names = NULL
    ),
    unit = if (identical(as.integer(record$assignment_stage), 1L)) {
      "strata"
    } else {
      "pools"
    }
  )
}

#' Range formatter for realization lines: "4" or "2 to 12"
#' @noRd
summary_range <- function(v, fmt = function(x) format(x, trim = TRUE)) {
  v <- v[!is.na(v)]
  if (length(v) == 0) {
    return("?")
  }
  if (min(v) == max(v)) {
    fmt(min(v))
  } else {
    paste0(fmt(min(v)), " to ", fmt(max(v)))
  }
}

#' The realization of one stage, read from its digest record
#'
#' Pools resolved by the design and never reached are counted apart, in
#' `n_universe_pools`. Pools sharing a stratum label under different
#' parents are never merged. `n` excludes reserve units, and holds one count
#' per pool and replicate when the realized size varies between replicates,
#' and `n_by_replicate` then holds the stage total of each replicate.
#' `f` is the realized take `n_realized / N`, `NULL` when it is undefined.
#' @param replicate_ids The replicate ids recorded at execution, so that a
#'   replicate with no selection counts zero. NULL reads them from the
#'   selections.
#' @noRd
summary_digest_realization <- function(
  st,
  is_replicated,
  random_size = NULL,
  replicate_ids = NULL
) {
  pools <- st$pools
  resolved <- pools$chance_status == "design_resolved"
  n_universe <- nrow(pools)
  any_resolved <- any(resolved)
  pools <- pools[!resolved, , drop = FALSE]

  is_wr <- identical(st$chance_kind, "expected_hits")
  # Fall back only for older digests without design semantics.
  if (is_null(random_size)) {
    random_size <- all(is.na(pools$n_target))
  }

  # Replicate-varying realized sizes collapse to a range.
  varies <- FALSE
  n_by_replicate <- NULL
  n_realized <- pools$n_realized
  if (anyNA(n_realized)) {
    sel <- st$selected
    if (!is_null(sel) && "replicate" %in% names(sel)) {
      reps <- sort(unique(sel$replicate))
      if (
        !is_null(replicate_ids) && all(as.character(reps) %in% replicate_ids)
      ) {
        reps <- replicate_ids
      }
      counts <- table(
        factor(sel$pool_id, levels = pools$pool_id),
        factor(sel$replicate, levels = reps)
      )
      n_realized <- as.integer(counts)
      n_by_replicate <- as.integer(colSums(counts))
      varies <- TRUE
    }
  }
  # A reserve stage selects a list, its take followed by its reserve.
  n_reserve <- pools$n_reserve
  has_reserve <- !is_null(n_reserve) && !anyNA(n_reserve)
  # A later cohort draws from the units its exclusion left, and its
  # weights count the whole listing.
  excluded <- pools$n_excluded
  listed <- if (!is_null(excluded) && !anyNA(excluded) && any(excluded > 0)) {
    pools$N + excluded
  }
  f_defined <- !is_wr &&
    !varies &&
    !anyNA(n_realized) &&
    !anyNA(pools$N) &&
    all(pools$N > 0)

  list(
    source = "digest",
    unit_level = st$unit_level,
    single = nrow(pools) == 1L &&
      is_null(st$strata) &&
      all(is.na(pools$parent_unit)),
    is_wr = is_wr,
    varies = varies,
    any_resolved = any_resolved,
    n_pools = nrow(pools),
    n_universe_pools = n_universe,
    noun = if (!is_null(st$strata) && all(is.na(pools$parent_unit))) {
      "strata"
    } else {
      "pools"
    },
    N = pools$N,
    n = if (has_reserve) n_realized - n_reserve else n_realized,
    n_by_replicate = n_by_replicate,
    n_reserve = if (has_reserve) n_reserve,
    f = if (f_defined) n_realized / pools$N,
    listed = listed,
    f_listed = if (f_defined && !is_null(listed)) n_realized / listed,
    n_expected = if (random_size && !anyNA(pools$n_expected)) {
      sum(pools$n_expected)
    },
    per_replicate = is_replicated && !varies,
    scope = st$scope,
    diagnostics = summary_stage_diagnostics(st$diagnostics)
  )
}

#' Method diagnostics of a digest stage: balance by term, count bounds and
#' spatial spread
#' @noRd
summary_stage_diagnostics <- function(diags) {
  balance <- if (!is_null(diags$balance)) {
    agg <- stats::aggregate(
      cbind(target, realized) ~ term,
      data = diags$balance,
      FUN = sum
    )
    agg$residual <- agg$realized - agg$target
    agg
  }
  list(
    balance = balance,
    bounds = if (!is_null(diags$bounds)) {
      c(
        satisfied = sum(diags$bounds$satisfied),
        levels = nrow(diags$bounds)
      )
    },
    spatial = if (!is_null(diags$spatial)) {
      list(
        variables = diags$spatial$variables,
        n_duplicate_coordinates = diags$spatial$n_duplicate_coordinates
      )
    }
  )
}

#' The sample the stage sections describe
#'
#' The rows of a shared-weight sample are targets, and its stages describe
#' the source selection, so their figures come from the source sample that
#' the weight-share record keeps.
#' @noRd
summary_stage_sample <- function(object) {
  attr(object, "metadata")$weight_share$source_sample %||% object
}

#' The parents of a sample of no rows, as the sample before the stage that
#' emptied it
#'
#' `NULL` unless the sample has no rows and its execution recorded the stage
#' that emptied it, with the rows it emptied. Rows a single call kept get
#' the stages above and the call's records of empty parents. That stage's
#' number is kept as the `emptied_at` attribute, and whether its parents
#' were all empty, as opposed to a random-size draw taking none, as
#' `parents_empty`.
#' @noRd
summary_parent_sample <- function(sample) {
  emptied <- attr(sample, "metadata")$emptied
  if (nrow(sample) > 0L || is_null(emptied)) {
    return(NULL)
  }
  rows <- emptied$rows
  stage <- emptied$stage
  above <- get_stages_executed(sample)
  above <- above[above < stage]
  if (length(above) == 0L) {
    return(NULL)
  }
  # Rows a continuation kept are a sample, with its digest and records.
  if (is_null(attr(rows, "stages_executed"))) {
    records <- Filter(
      function(r) r$stage < stage,
      attr(sample, "metadata")$empty_parents
    )
    rows <- new_tbl_sample(
      rows,
      design = get_design(sample),
      stages_executed = above,
      seed = attr(sample, "seed"),
      metadata = list(empty_parents = records)
    )
  }
  class(rows) <- class(sample)
  attr(rows, "emptied_at") <- stage
  attr(rows, "parents_empty") <- isTRUE(emptied$parents_empty)
  rows
}

#' The rows the selected units of empty parents had, by the stage that
#' found them empty
#' @noRd
summary_held_rows <- function(sample) {
  Filter(
    function(r) {
      is.na(r$replicate %||% NA) &&
        is.data.frame(r$rows) &&
        nrow(r$rows) > 0L
    },
    attr(sample, "metadata")$empty_parents
  )
}

#' The rows that count at stage `k`: the sample's, and those of the units
#' that a later stage found empty
#'
#' Only the columns the fallback counts are bound, since a column that a
#' later frame replaced can hold another type in the rows kept earlier. A
#' key column whose types still differ leaves the sample's rows alone.
#' @noRd
summary_with_held_rows <- function(rows, held, k, design) {
  extra <- Filter(function(r) r$stage > k, held)
  if (length(extra) == 0L) {
    return(rows)
  }
  spec <- design$stages[[k]]
  read <- c(
    stage_column(c("fpc", "reserve"), k),
    draw_columns(seq_len(k)),
    collect_ancestor_cluster_vars(design, k),
    spec$strata$vars,
    spec$clusters$vars
  )
  keep <- function(x) {
    x <- as.data.frame(x)
    x[intersect(read, names(x))]
  }
  tryCatch(
    vctrs::vec_rbind(keep(rows), !!!lapply(extra, function(r) keep(r$rows))),
    vctrs_error_incompatible_type = function(e) rows
  )
}

#' The realization of one stage, read from the `.fpc_k` columns when no
#' digest records it
#'
#' A with-replacement stage counts its draws or selected units. Otherwise a
#' pool is a parent by stratum, `n` excludes reserve units and `f` is the
#' listed take `n_list / N`. `available` is `FALSE` without an `.fpc_k`
#' column. `replicate` names the replicate the figures come from when the
#' rows stack several, because the columns do not tell the others apart.
#' @noRd
summary_fallback_realization <- function(
  object_for_alloc,
  design,
  stage_spec,
  stage_idx,
  replicate = NULL
) {
  fpc_col <- stage_column("fpc", stage_idx)
  if (!fpc_col %in% names(object_for_alloc)) {
    return(list(source = "fpc", available = FALSE))
  }
  out <- list(
    source = "fpc",
    available = TRUE,
    unit_level = if (is_null(stage_spec$clusters)) "element" else "cluster",
    replicate = replicate
  )

  stage_method <- stage_spec$draw_spec$method
  is_wr_stage <- stage_method %in%
    multi_hit_methods ||
    identical(stage_spec$draw_spec$method_type, "wr")

  # Full identity key for this stage's units
  ancestor_vars <- intersect(
    collect_ancestor_cluster_vars(design, stage_idx),
    names(object_for_alloc)
  )
  stage_strata_vars <- if (!is_null(stage_spec$strata)) {
    intersect(stage_spec$strata$vars, names(object_for_alloc))
  } else {
    character(0)
  }
  if (!is_null(stage_spec$clusters)) {
    stage_unit_vars <- unique(c(ancestor_vars, stage_spec$clusters$vars))
    stage_unit_vars <- intersect(stage_unit_vars, names(object_for_alloc))
  } else {
    stage_unit_vars <- NULL
  }

  if (is_wr_stage) {
    draw_col <- stage_column("draw", stage_idx)
    if (draw_col %in% names(object_for_alloc)) {
      occurrence_vars <- unique(c(
        ancestor_vars,
        stage_strata_vars,
        draw_col
      ))
      n_selected <- nrow(dplyr::distinct(
        object_for_alloc,
        across(all_of(occurrence_vars))
      ))
      count_label <- "draws"
    } else if (!is_null(stage_unit_vars)) {
      n_selected <- nrow(dplyr::distinct(
        object_for_alloc,
        across(all_of(stage_unit_vars))
      ))
      count_label <- "selected clusters"
    } else {
      n_selected <- nrow(object_for_alloc)
      count_label <- "selected units"
    }
    return(c(
      out,
      list(is_wr = TRUE, n_selected = n_selected, count_label = count_label)
    ))
  }

  # A later stage draws within each unit its parent stages selected, once
  # per hit of a with-replacement parent, so a pool is a parent by stratum.
  prior <- seq_len(stage_idx - 1L)
  multi_hit <- vapply(
    prior,
    function(i) {
      is_multi_hit_method(design$stages[[i]]$draw_spec)
    },
    logical(1)
  )
  pool_vars <- unique(c(
    ancestor_vars,
    intersect(draw_columns(prior[multi_hit]), names(object_for_alloc)),
    stage_strata_vars
  ))
  count_data <- object_for_alloc
  if (!is_null(stage_unit_vars)) {
    count_data <- count_data |>
      distinct(
        across(all_of(unique(c(pool_vars, stage_unit_vars)))),
        .keep_all = TRUE
      )
  }
  # A reserve stage lists its take followed by its reserve.
  reserve_col <- stage_column("reserve", stage_idx)
  has_reserve <- reserve_col %in% names(count_data)
  in_reserve <- if (has_reserve) {
    count_data[[reserve_col]] > 0L
  } else {
    rep(FALSE, nrow(count_data))
  }

  if (length(pool_vars) == 0L) {
    N <- count_data[[fpc_col]][1]
    return(c(
      out,
      list(
        is_wr = FALSE,
        single = TRUE,
        N = N,
        n = sum(!in_reserve),
        n_reserve = if (has_reserve) sum(in_reserve),
        f = nrow(count_data) / N
      )
    ))
  }
  count_data$.in_reserve <- in_reserve
  alloc_tbl <- count_data |>
    group_by(across(all_of(pool_vars))) |>
    summarise(
      N_h = .data[[fpc_col]][1],
      n_list = n(),
      n_reserve = sum(.data$.in_reserve),
      .groups = "drop"
    )
  c(
    out,
    list(
      is_wr = FALSE,
      single = FALSE,
      n_pools = nrow(alloc_tbl),
      noun = if (length(ancestor_vars) == 0L) "strata" else "pools",
      N = alloc_tbl$N_h,
      n = alloc_tbl$n_list - alloc_tbl$n_reserve,
      n_reserve = if (has_reserve) alloc_tbl$n_reserve,
      f = alloc_tbl$n_list / alloc_tbl$N_h
    )
  )
}

#' Summarize a frame stack
#'
#' Reports the components, their membership columns and seeds, and how the
#' sampled rows fall across the domains: the frame sets units belong to. A
#' domain holding no rows is not shown, because absence from a sample is not
#' evidence that the domain is empty in the population.
#'
#' The counts are rows, not distinct units. A unit listed in two frames and
#' selected from both appears twice, once per frame that selected it, which is
#' exactly the double count a composite weight has to resolve.
#'
#' @param object A `frame_stack` produced by [stack_frames()].
#' @param ... Must be empty.
#'
#' @return A `summary_frame_stack` object, which prints the summary below
#'   and returns it invisibly. `format()` returns the printed lines. Its fields hold the figures the print shows: `n_frames`, `n_rows`, `key`
#'   (the key columns), `frames` (a tibble with one row per component, its
#'   `frame` name, `rows`, `membership` column and `seed`, `NA` when the
#'   component has none), `domains` (a tibble with the `rows` of each
#'   `domain` that holds some, in the printed order) and `coverage`. It is
#'   `NULL` unless a component shares weights, and otherwise holds the
#'   coverage `status` (`"known"`, `"incompatible"` or `"unknown"`) and the
#'   `orphan_clusters` that no frame reaches when it is known.
#'
#' @examples
#' population <- data.frame(
#'   person_id = 1:60,
#'   in_landline = rep(c(TRUE, FALSE), times = c(40, 20)),
#'   in_cell = rep(c(FALSE, TRUE), times = c(10, 50))
#' )
#'
#' frames <- stack_frames(
#'   landline = sampling_design() |>
#'     draw(n = 10) |>
#'     execute(population[population$in_landline, ], seed = 1),
#'   cell = sampling_design() |>
#'     draw(n = 12) |>
#'     execute(population[population$in_cell, ], seed = 2),
#'   membership = c(landline = "in_landline", cell = "in_cell"),
#'   key = person_id
#' )
#'
#' summary(frames)
#'
#' @family multiple frames
#' @export
summary.frame_stack <- function(object, ...) {
  rlang::check_dots_empty()
  membership <- attr(object, "membership")
  nms <- names(object)
  frames <- tibble::tibble(
    frame = nms,
    rows = vapply(object, nrow, integer(1), USE.NAMES = FALSE),
    membership = unname(as.character(membership[nms])),
    seed = vapply(
      object,
      function(component) {
        seed <- attr(component, "seed")
        if (is_null(seed)) NA_real_ else as.numeric(seed)
      },
      numeric(1),
      USE.NAMES = FALSE
    )
  )
  counts <- frame_domain_counts(object)
  coverage <- stack_share_coverage(object)
  structure(
    list(
      n_frames = length(object),
      n_rows = sum(frames$rows),
      key = attr(object, "key"),
      frames = frames,
      domains = tibble::tibble(
        domain = names(counts),
        rows = as.integer(counts)
      ),
      coverage = if (!identical(coverage$status, "not_applicable")) {
        list(status = coverage$status, orphan_clusters = coverage$clusters)
      }
    ),
    class = "summary_frame_stack"
  )
}

#' @rdname summary.frame_stack
#' @export
format.summary_frame_stack <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  frames <- x$frames
  frames$rows <- fmt_count(frames$rows)
  frames$seed <- ifelse(
    is.na(frames$seed),
    "none",
    format(frames$seed, scientific = FALSE, trim = TRUE)
  )
  domains <- x$domains
  domains$rows <- fmt_count(domains$rows)
  title <- fmt_anchor(
    "Frame stack",
    paste0(
      x$n_frames,
      if (x$n_frames == 1L) " frame, " else " frames, ",
      fmt_count(x$n_rows),
      " rows, key ",
      stack_key_text(x$key)
    ),
    width
  )
  coverage <- x$coverage
  c(
    title,
    "",
    "Frames",
    fmt_table(frames, align = stack_align(frames), width = width),
    "",
    "Domains (sample rows)",
    fmt_table(domains, align = c("left", "right"), width = width),
    if (!is_null(coverage)) {
      n_orphan <- length(coverage$orphan_clusters)
      c(
        "",
        "Coverage",
        fmt_kv_block(
          list(list(
            label = "status",
            items = switch(
              coverage$status,
              known = c(
                "known",
                if (n_orphan == 0L) {
                  "every target cluster is reached"
                } else {
                  paste(
                    fmt_count(n_orphan),
                    if (n_orphan == 1L) "target cluster" else "target clusters",
                    "reached by no frame"
                  )
                }
              ),
              incompatible = c(
                "incompatible",
                "the frames describe different target populations"
              ),
              c("unknown", "not established over the union of the frames")
            )
          )),
          width = width
        )
      )
    }
  )
}

#' @rdname summary.frame_stack
#' @param x A `summary_frame_stack` object.
#' @export
print.summary_frame_stack <- function(x, ...) {
  print_formatted(x, ...)
}

#' The selected parents a stage found empty
#'
#' Read from the metadata record rather than the digest, so it holds under
#' `frame_digest = "none"`. `NULL` when the stage found none.
#' @noRd
summary_empty_parent_counts <- function(records, stage_idx) {
  records <- Filter(function(r) identical(r$stage, stage_idx), records)
  if (length(records) == 0L) {
    return(NULL)
  }
  list(
    counts = vapply(records, function(r) r$n, integer(1)),
    replicated = any(
      !is.na(vapply(records, function(r) r$replicate, integer(1)))
    )
  )
}

#' Units a stage took with certainty, counted from the sample
#'
#' Read from `.certainty_k`, which every storage mode of the digest and no
#' digest at all leave on the sample. Counting from the digest's unit table
#' saw certainty only under `frame_digest = "full"`, so the default summary
#' hid 194 certainty selections. A clustered stage counts its units, keyed
#' by their ancestry. A stage with replacement marks only the units a
#' declared rule took once.
#'
#' A certain unit whose pool holds only itself (`.fpc_k` of 1) is counted
#' apart, as `single_unit`, because a reader takes "certainty" to mean a
#' unit large enough to be taken for its size.
#' @noRd
summary_certainty_count <- function(sample, design, stage_idx) {
  col <- stage_column("certainty", stage_idx)
  if (!col %in% names(sample) || nrow(sample) == 0L) {
    return(no_certainty())
  }
  certain <- sample[[col]] %in% TRUE
  fpc <- sample[[stage_column("fpc", stage_idx)]]
  single <- if (is_null(fpc)) rep(FALSE, length(certain)) else fpc %in% 1
  spec <- design$stages[[stage_idx]]
  count <- if (is_null(spec$clusters)) {
    function(rows) sum(rows)
  } else {
    keys <- intersect(
      unique(c(
        collect_ancestor_cluster_vars(design, stage_idx),
        spec$clusters$vars
      )),
      names(sample)
    )
    df <- as.data.frame(sample)
    function(rows) nrow(vctrs::vec_unique(df[rows, keys, drop = FALSE]))
  }
  c(
    certainty = as.integer(count(certain & !single)),
    single_unit = as.integer(count(certain & single))
  )
}

#' @noRd
no_certainty <- function() {
  c(certainty = 0L, single_unit = 0L)
}
