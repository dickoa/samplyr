#' Print methods for samplyr objects
#'
#' Designs, comparisons, frame stacks, rotation programs and the
#' specifications they take print as plain text, wrapped to
#' `getOption("width")`. Each class has a `format()` method that returns the
#' lines `print()` writes, so the output can be captured or written to a
#' file.
#'
#' A design prints one block per stage, headed `Stage k` or
#' `Stage k: label`, with one line for each of `stratify`, `cluster` and
#' `draw` that the stage sets. A stage with no draw yet shows
#' `draw  (not set)`. A design read back with [read_design()] adds a
#' `Receipt` block with the seed and the rows of its execution, and reports
#' when no frame fingerprint was saved.
#'
#' The header of a `tbl_sample` keeps the layout of a tibble. Its `Sampling`
#' line counts the units of the last stage, named as units, clusters or
#' draws, over the units of the frame when the frame digest records them. A
#' reserve list is counted separately, as in "65/44,570 units and 39
#' reserves", which describes the draw and stays the same once reserves are
#' finalized.
#' Its `Weights` line gives the mean and range of `.weight`, or the one
#' value when every weight is equal. [summary.tbl_sample()] gives the
#' figures of each stage.
#'
#' @name print.samplyr
#' @family helpers
#' @param x Object to print
#' @param ... Must be empty.
#' @return For `print()` methods, `x` invisibly. For `format()` methods, a
#'   character vector with one element per printed line.
NULL

#' @rdname print.samplyr
#' @export
format.sampling_design <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  title <- x$title %||% "Sampling design"
  n_stages <- length(x$stages)
  if (design_is_blank(x)) {
    return(fmt_anchor(title, "empty", width))
  }
  out <- fmt_anchor(
    title,
    paste(n_stages, if (n_stages == 1L) "stage" else "stages"),
    width
  )
  for (i in seq_len(n_stages)) {
    out <- c(
      out,
      "",
      stage_heading_lines(x$stages[[i]]$label, i, width),
      fmt_kv_block(
        design_stage_entries(x, i),
        label_width = design_verb_width,
        width = width
      )
    )
  }
  receipt <- format_receipt(x, width)
  if (length(receipt) > 0L) {
    out <- c(out, "", receipt)
  }
  out
}

#' @rdname print.samplyr
#' @export
print.sampling_design <- function(x, ...) {
  rlang::check_dots_empty()
  print_formatted(x)
}

#' The value column of the verb lines, after the widest verb, `stratify`
#' @noRd
design_verb_width <- 10L

#' A design of one stage with nothing declared
#' @noRd
design_is_blank <- function(design) {
  stage <- design$stages[[1L]]
  length(design$stages) == 1L &&
    is_null(stage$label) &&
    is_null(stage$strata) &&
    is_null(stage$clusters) &&
    is_null(stage$draw_spec)
}

#' `Stage k: Label`, or `Stage k` when the stage has no label
#' @noRd
stage_heading <- function(label, k, prefix = "Stage") {
  head <- paste(prefix, k)
  if (is_null(label) || identical(label, paste("Stage", k))) {
    head
  } else {
    paste0(head, ": ", label)
  }
}

#' A stage heading wrapped to the line, its label continued under its start
#'
#' `meta` is a state shown in parentheses after the label, as in
#' `fmt_anchor()`.
#' @noRd
stage_heading_lines <- function(
  label,
  k,
  width,
  prefix = "Stage",
  meta = NULL
) {
  heading <- stage_heading(label, k, prefix)
  head <- paste0(prefix, " ", k, ": ")
  exdent <- if (startsWith(heading, head)) {
    min(fmt_display_width(head), width %/% 2L)
  } else {
    2L
  }
  fmt_anchor(heading, meta, width, exdent)
}

#' The `stratify`, `cluster` and `draw` lines of one stage, as label
#' entries for `fmt_kv_block()`
#'
#' With `sizes = FALSE`, the requested sizes and the inputs of the allocation
#' are left out of the draw line and the method is qualified, as in the
#' summary of a sample.
#' @noRd
design_stage_entries <- function(design, k, sizes = TRUE) {
  stage <- design$stages[[k]]
  entries <- list()
  if (!is_null(stage$strata)) {
    entries <- c(
      entries,
      list(list(
        label = "stratify",
        items = strata_items(stage$strata, sizes = sizes)
      ))
    )
  }
  if (!is_null(stage$clusters)) {
    entries <- c(
      entries,
      list(list(label = "cluster", items = cluster_items(stage$clusters)))
    )
  }
  draw_items <- if (is_null(stage$draw_spec)) {
    "(not set)"
  } else {
    draw_items(
      stage$draw_spec,
      has_strata = !is_null(stage$strata),
      alloc = stage$strata$alloc,
      parent = nearest_parent_units(design, k),
      sizes = sizes
    )
  }
  c(entries, list(list(label = "draw", items = draw_items)))
}

#' The items of a `stratify` line: the variables with the allocation rule,
#' then the inputs that drive the allocation and the variance strata
#' @noRd
strata_items <- function(strata, sizes = TRUE) {
  vars <- strata$vars
  if (!is_null(strata$alloc)) {
    last <- length(vars)
    vars[[last]] <- paste0(vars[[last]], " (", strata$alloc, ")")
  }
  inputs <- if (sizes) {
    tables <- c(
      variance = "variance",
      cost = "cost",
      cv = "cv",
      importance = "importance"
    )
    c(
      unlist(lapply(names(tables), function(arg) {
        value <- strata[[tables[[arg]]]]
        if (!is_null(value)) {
          n <- NROW(value)
          paste0(arg, " = <", n, if (n == 1L) " stratum>" else " strata>")
        }
      })),
      if (!is_null(strata$power) && !identical(strata$power, 0.5)) {
        paste0("power = ", strata$power)
      }
    )
  }
  variance_strata <- if (!is_null(strata$variance_strata)) {
    paste0(
      "variance_strata = ",
      paste(strata$variance_strata, collapse = ", ")
    )
  }
  c(vars, inputs, variance_strata)
}

#' The items of a `cluster` line
#' @noRd
cluster_items <- function(clusters) {
  vars <- declared_cluster_vars(clusters)
  if (length(clusters$within) > 0L) {
    last <- length(vars)
    vars[[last]] <- paste0(
      vars[[last]],
      " (within ",
      paste(clusters$within, collapse = ", "),
      ")"
    )
  }
  c(vars, if (isFALSE(clusters$nest)) "nest = FALSE")
}

#' The items of a `draw` line: the method, then every argument the user set
#'
#' A scalar `n` or `frac` is printed with its scope: `(total)` under an
#' allocation, `(per stratum)` without one, and `(per <id>)` below a
#' clustered stage. A named vector is printed with its key, or as its length
#' when it is long.
#' @noRd
draw_items <- function(
  draw,
  has_strata = FALSE,
  alloc = NULL,
  parent = NULL,
  sizes = TRUE
) {
  per_parent <- if (length(parent) > 0L) {
    paste0("per ", paste(parent, collapse = "/"))
  }
  scoped <- function(value_name, value) {
    if (is.data.frame(value)) {
      return(paste0(
        value_name,
        " = <data frame, ",
        paste(c("per stratum", per_parent), collapse = ", "),
        ">"
      ))
    }
    keys <- names(value)
    if (length(value) > 1L && !is_null(keys)) {
      return(paste0(
        value_name,
        " = <",
        length(value),
        " named values, ",
        paste(c("per stratum", per_parent), collapse = ", "),
        ">"
      ))
    }
    stratum <- if (!is_null(keys)) {
      keys
    } else if (has_strata) {
      if (is_null(alloc)) "per stratum" else "total"
    }
    tags <- c(stratum, per_parent)
    paste0(
      value_name,
      " = ",
      value,
      if (length(tags) > 0L) paste0(" (", paste(tags, collapse = ", "), ")")
    )
  }

  size_items <- if (sizes) {
    c(
      if (!is_null(draw$certainty_plan)) {
        paste0("n = ", format_certainty_plan(draw$certainty_plan))
      } else if (!is_null(draw$n)) {
        scoped("n", draw$n)
      },
      if (!is_null(draw$frac)) scoped("frac", draw$frac),
      if (!is_null(draw$min_n)) paste0("min_n = ", draw$min_n),
      if (!is_null(draw$max_n)) paste0("max_n = ", draw$max_n)
    )
  }
  certainty_items <- if (sizes) {
    unlist(lapply(c("certainty_size", "certainty_prop"), function(arg) {
      value <- draw[[arg]]
      if (is.data.frame(value)) {
        paste0(arg, " = <data frame, per stratum>")
      } else if (!is_null(value)) {
        paste0(arg, " = ", value)
      }
    }))
  }
  non_default <- c(
    certainty_overflow = "error",
    on_empty = "error",
    round = "up"
  )
  if (!sizes) {
    non_default <- non_default["on_empty"]
  }
  setting_items <- unlist(lapply(names(non_default), function(arg) {
    value <- draw[[arg]]
    if (!is_null(value) && !identical(value, non_default[[arg]])) {
      paste0(arg, " = ", value)
    }
  }))
  aux <- c(
    draw$aux,
    if (!is_null(draw$bounds)) paste0("bound(", draw$bounds, ")")
  )

  method <- draw$method
  if (!sizes) {
    method <- paste0(
      method,
      if (method %in% pmr_methods) {
        " (minimum replacement)"
      } else if (is_multi_hit_method(draw)) {
        " (with replacement)"
      },
      if (identical(draw$method_probabilities, "approximate")) {
        " (approximate probabilities)"
      }
    )
  }
  c(
    method,
    size_items,
    if (!is_null(draw$mos)) paste0("mos = ", draw$mos),
    certainty_items,
    setting_items,
    if (!is_null(draw$prn)) paste0("prn = ", draw$prn),
    if (length(aux) > 0L) paste0("aux = ", paste(aux, collapse = ", ")),
    if (!is_null(draw$spread)) {
      paste0("spread = ", paste(draw$spread, collapse = ", "))
    },
    if (!is_null(draw$control)) {
      paste0(
        "control = ",
        paste(vapply(draw$control, rlang::as_label, ""), collapse = ", ")
      )
    },
    if (sizes && identical(draw$on_capped, "error")) "on_capped = error",
    if (sizes && !is_null(draw$reserve)) paste0("reserve = ", draw$reserve)
  )
}

#' The receipt of a design read from a file with its execution record
#'
#' The `fingerprint` line appears only when no frame fingerprint was saved.
#' @noRd
format_receipt <- function(x, width = fmt_width()) {
  receipt <- attr(x, "execution")
  if (is_null(receipt)) {
    return(character(0))
  }
  executed <- as.integer(unlist(receipt$stages_executed))
  n_total <- length(x$stages)
  info <- attr(x, "frame_info")
  entries <- list(list(
    label = "executed",
    items = c(
      if (length(executed) < n_total) {
        paste0(
          if (length(executed) == 1L) "stage " else "stages ",
          length(executed),
          "/",
          n_total
        )
      },
      if (is_null(receipt$seed)) "no seed" else paste("seed", receipt$seed),
      if (!is_null(receipt$n_selected)) {
        paste(
          fmt_count(receipt$n_selected),
          if (receipt$n_selected == 1) "row" else "rows"
        )
      }
    )
  ))
  if (is_null(info$fingerprint) && is_null(info$fingerprints)) {
    entries <- c(
      entries,
      list(list(
        label = "fingerprint",
        items = "none (frame not verified on replay)"
      ))
    )
  }
  c("Receipt", fmt_kv_block(entries, width = width))
}

#' The sizes of each stage in a certainty-aware svyplan plan
#'
#' At stage 1 the units are selected by the plan's classification, so the
#' certainty and drawn PSU counts are shown. At the stage below, each PSU has
#' a separate sample size, labeled by the PSU id column.
#' @noRd
format_certainty_plan <- function(plan) {
  register <- plan$register
  if (identical(plan$role, "take")) {
    takes <- range(register$take_2)
    size <- if (takes[1] == takes[2]) {
      takes[1]
    } else {
      paste(takes[1], "to", takes[2])
    }
    return(paste0("<svyplan plan, ", size, " per ", plan$id_var, ">"))
  }
  zone <- if (!is_null(plan$n_psu_per_zone)) {
    paste(plan$n_psu_per_zone, "per zone")
  }
  paste0(
    "<",
    paste(
      c(
        "svyplan plan",
        paste(sum(register$certainty), "certainty"),
        paste(sum(plan$n_psu_draw), "drawn"),
        zone,
        "per stratum"
      ),
      collapse = ", "
    ),
    ">"
  )
}

#' @noRd
format_control_quos <- function(control_quos) {
  if (is_null(control_quos) || length(control_quos) == 0) {
    return(NULL)
  }

  labels <- vapply(
    control_quos,
    function(q) {
      rlang::as_label(q)
    },
    character(1)
  )

  if (length(labels) == 1) {
    labels
  } else {
    paste0("c(", paste(labels, collapse = ", "), ")")
  }
}

#' Whether an executed digest path contains expected numbers of hits
#'
#' A count of population units cannot be the denominator of sample coverage
#' for `expected_hits`: draw occurrences may exceed both distinct selected
#' units and the frame universe. The check is restricted to the stages
#' reported, so a partial execution is described from its realized path
#' only.
#' @noRd
digest_path_has_expected_hits <- function(digest, stage_ids) {
  if (is_null(digest) || length(digest$stages) == 0L) {
    return(FALSE)
  }
  digest_stage_ids <- vapply(
    digest$stages,
    function(st) st$stage_id,
    integer(1)
  )
  stages <- digest$stages[digest_stage_ids %in% stage_ids]
  any(vapply(
    stages,
    function(st) identical(st$chance_kind, "expected_hits"),
    logical(1)
  ))
}

#' The `Sampling` line of the tbl_sample header
#'
#' The stage count and the units of the last stage, named `units`,
#' `clusters` or `draws`, over their universe when the digest records it
#' (see `digest_header_total()`), as in "1 stage | 130/44,570 clusters".
#' Reserves follow the units, as in summary(). There is no line without a digest, or when the realized count varies
#' between replicates.
#' @noRd
digest_coverage_line <- function(x) {
  digest <- read_frame_digest(x)
  if (is_null(digest) || identical(digest$status, "invalidated")) {
    return(character(0))
  }
  stages <- digest$stages
  k <- length(stages)
  # Partial replicated digests cannot state sample coverage.
  if (k < length(get_stages_executed(x))) {
    return(character(0))
  }
  last <- stages[[k]]
  reserves <- 0
  if (!is_null(sample_occasion(x))) {
    realized <- occasion_realized_units(x)
    reserves <- attr(realized, "reserves") %||% 0
  } else if (!anyNA(last$pools$n_realized)) {
    realized <- sum(last$pools$n_realized)
    # A reserve list is counted separately from the units, as in summary().
    n_reserve <- last$pools$n_reserve
    if (!is_null(n_reserve) && !anyNA(n_reserve)) {
      reserves <- sum(n_reserve)
      realized <- realized - reserves
    }
  } else {
    realized <- NA_real_
  }
  if (is.na(realized)) {
    return(character(0))
  }
  noun <- if (identical(last$chance_kind, "expected_hits")) {
    "draws"
  } else if (identical(last$unit_level, "cluster")) {
    "clusters"
  } else {
    "units"
  }
  total <- digest_header_total(digest, get_stages_executed(x))
  count <- if (is.na(total)) {
    fmt_count(realized)
  } else {
    paste0(fmt_count(realized), "/", fmt_count(total))
  }
  c(
    "Sampling" = paste0(
      k,
      if (k == 1L) " stage" else " stages",
      " | ",
      count,
      " ",
      noun,
      if (reserves > 0) {
        paste0(
          " and ",
          fmt_count(reserves),
          if (reserves == 1) " reserve" else " reserves"
        )
      }
    )
  )
}

#' The units of the last stage of an occasion returned by `execute(master,
#' period = )`
#'
#' The digest of an occasion records the master's draw, so the count is read
#' from the stage record `summary()` stores, and the header and the summary
#' give the same number, with the reserves in the attribute `reserves`. `NA`
#' when that stage has no figures.
#' @noRd
occasion_realized_units <- function(x) {
  stages <- get_stages_executed(x)
  replicated <- has_multiple_replicates(x) && !anyNA(x$.replicate)
  records <- summary_stages(x, get_design(x), stages, replicated)
  r <- records[[max(stages)]]$realization
  if (!isTRUE(r$available %||% TRUE) || isTRUE(r$varies)) {
    return(NA_real_)
  }
  if (identical(r$source, "fpc") && r$is_wr) {
    return(r$n_selected)
  }
  structure(sum(r$n), reserves = sum(r$n_reserve %||% 0))
}

#' The universe the header divides the realized count by, or `NA`
#'
#' The ultimate units of the frame for an element-level last stage, and the
#' clusters of the frame for a single clustered stage over the universe.
#' None when the executed path has a with-replacement stage.
#' @noRd
digest_header_total <- function(digest, stages_executed) {
  if (digest_path_has_expected_hits(digest, stages_executed)) {
    return(NA_real_)
  }
  stages <- digest$stages
  last <- stages[[length(stages)]]
  if (identical(last$unit_level, "cluster")) {
    if (
      length(stages) == 1L &&
        identical(last$scope, "universe") &&
        !anyNA(last$pools$N)
    ) {
      return(sum(last$pools$N))
    }
    return(NA_real_)
  }
  digest_universe_units(digest)
}

#' Complete ultimate-unit universe denominator of a digest, or NA
#'
#' A number only when the digest supports it: an element-level last
#' stage, and either a universe-scope single element stage or a
#' universe-scope cluster first stage with complete descendant counts, read
#' from the same frame as the last stage. With one register per stage, or a
#' listing supplied to a continuation, the first frame's descendants are not
#' the units the last stage drew from, and the ratio read "15/13 units".
#' @noRd
digest_universe_units <- function(digest) {
  stages <- digest$stages
  k <- length(stages)
  first <- stages[[1]]
  if (!identical(stages[[k]]$unit_level, "element")) {
    return(NA_real_)
  }
  if (!identical(first$frame_ref, stages[[k]]$frame_ref)) {
    return(NA_real_)
  }
  if (k == 1L) {
    if (identical(first$scope, "universe") && !anyNA(first$pools$N)) {
      return(sum(first$pools$N))
    }
    return(NA_real_)
  }
  if (
    identical(first$unit_level, "cluster") &&
      identical(first$scope, "universe") &&
      !is_null(first$units) &&
      "n_descendants" %in% names(first$units) &&
      !anyNA(first$units$n_descendants)
  ) {
    return(sum(first$units$n_descendants))
  }
  NA_real_
}

#' Mean and range of weights, each to three significant digits
#'
#' Significant digits keep a weight below 0.01 or above 1,000 readable,
#' where fixed decimals print 0 or noise. Weights from 1e-4 to below 1e7
#' print in fixed notation, others in scientific notation.
#' @noRd
format_weight_range <- function(w) {
  format_weight_summary(mean(w), min(w), max(w))
}

#' @noRd
format_weight_summary <- function(mean, min, max) {
  if (weights_equal(min, max)) {
    return(fmt_sig3(mean))
  }
  fmt <- function(v) {
    v <- signif(v, 3)
    fixed <- is.finite(v) && (v == 0 || (abs(v) >= 1e-4 && abs(v) < 1e7))
    format(v, scientific = !fixed, trim = TRUE)
  }
  paste0(fmt(mean), " [", fmt(min), ", ", fmt(max), "]")
}

#' @rdname print.samplyr
#' @return For `tbl_sum()`, a named character vector of header lines.
#' @export
tbl_sum.tbl_sample <- function(x, ...) {
  design <- get_design(x)
  share <- attr(x, "metadata")$weight_share
  dims <- paste(nrow(x), "\u00d7", ncol(x))
  if (!is_null(design$title)) {
    first <- c("A tbl_sample" = paste0(dims, " | ", design$title))
  } else {
    first <- c("A tbl_sample" = dims)
  }

  result <- first

  stages_exec <- get_stages_executed(x)
  n_total_stages <- length(design$stages)
  if (length(stages_exec) < n_total_stages) {
    result <- c(
      result,
      "Stages" = paste0(
        paste(stages_exec, collapse = ", "),
        "/",
        n_total_stages
      )
    )
  }

  result <- c(result, digest_coverage_line(x))

  result <- c(result, panel_header_line(x))

  if (has_multiple_replicates(x) && !anyNA(x$.replicate)) {
    n_reps <- n_replicates(x)
    result <- c(result, "Replicates" = as.character(n_reps))
  }

  if (inherits(x, "grouped_df")) {
    result <- c(
      result,
      "Groups" = paste(dplyr::group_vars(x), collapse = ", ")
    )
  }

  mods <- displayed_modifications(x)
  if (length(mods) > 0) {
    result <- c(result, "Modified" = paste(mods, collapse = ", "))
  }

  if (".weight" %in% names(x) && nrow(x) > 0) {
    w <- x$.weight
    # Label transformed weights as estimation weights.
    kind <- if (is_null(share)) "" else "shared, "
    result <- c(
      result,
      "Weights" = paste0(kind, format_weight_range(w))
    )
  }

  # Name the source population described by the recorded design.
  if (!is_null(share)) {
    result <- c(
      result,
      "Shared from" = paste0(
        nrow(share$source_sample),
        " sampled row",
        if (nrow(share$source_sample) == 1L) "" else "s"
      )
    )
  }

  result
}

#' @rdname print.samplyr
#' @param setup The setup object pillar passes to its footer method.
#' @return For `tbl_format_footer()`, a character vector of footer lines.
#' @export
tbl_format_footer.tbl_sample <- function(x, setup, ...) {
  footer <- NextMethod()
  if (is_null(occasion_draws_progress(x))) {
    return(footer)
  }
  # The rows are the master's. The drawn occasions are read from it.
  record <- sample_panel_record(x)
  call <- if (identical(record$certainty, "assigned")) {
    "execute(master, period = 1, subround = s)"
  } else {
    "execute(master, period = p)"
  }
  c(
    footer,
    pillar::style_subtle(paste0(
      "# ",
      cli::symbol$info,
      " These rows are the master's. Read a drawn ",
      "occasion with `",
      call,
      "`."
    ))
  )
}

#' The header line naming a sample's panels, subrounds or occasions
#'
#' For a subrounds sample, the line names its subrounds and the column that
#' contains them. For a rotation sample, it names its groups and whether
#' their occasions are declared in a schedule. For an occasion or period
#' returned by `execute(master, period = )`, it names which one it is.
#' @noRd
panel_header_line <- function(x) {
  record <- sample_panel_record(x)
  # A program selection drawn without panels still has an occasion.
  if (is_null(record) && !is_null(sample_occasion(x)$selection)) {
    return(c(Occasion = occasion_label(sample_occasion(x), NULL)))
  }
  if (is_null(record)) {
    return(NULL)
  }
  k <- as.integer(record$panels)
  periods <- identical(record$certainty, "assigned")
  occasion <- sample_occasion(x)
  if (!is_null(occasion)) {
    several <- length(occasion$occasion) > 1L
    if (periods) {
      label <- if (several) "Subrounds" else "Subround"
      return(stats::setNames(
        paste0(
          occasion_span(occasion$subround),
          " of ",
          k,
          if (isTRUE(occasion$provisional)) {
            ", provisional until every subround is drawn"
          }
        ),
        label
      ))
    }
    label <- if (several) "Occasions" else "Occasion"
    return(stats::setNames(occasion_label(occasion, record$schedule), label))
  }
  if (periods) {
    return(c(
      "Subrounds" = paste0(k, " (in .panel)"),
      "Drawn" = occasion_draws_progress(x)
    ))
  }
  schedule <- record$schedule
  if (is_null(schedule) || length(schedule) == 0L) {
    return(c("Panels" = paste0(k, " rotation groups, no schedule")))
  }
  pairs <- grid_pairs(schedule)
  n_periods <- length(unique(pairs$period))
  c(
    "Panels" = paste0(
      k,
      " rotation groups over ",
      n_periods,
      plural_suffix(n_periods, " period"),
      if (schedule_has_subrounds(schedule)) {
        paste0(", ", nrow(pairs), " subrounds")
      },
      if (schedule_has_cohorts(schedule)) ", with cohorts"
    ),
    "Drawn" = occasion_draws_progress(x)
  )
}

#' The occasions of a sample returned by `execute(master, period = )`, as
#' printed in its header
#'
#' Entire periods are printed as periods and other occasions as their pairs,
#' so a window read along a diagonal is shown as such.
#' @noRd
occasion_label <- function(occasion, schedule) {
  period <- occasion$period
  # A rotation program's part is numbered by the program, not by its own
  # schedule, and records the program's period and subround.
  if (!is_null(occasion$selection)) {
    if (isTRUE(occasion$n_subrounds > 1L)) {
      return(paste0("period.subround ", period, ".", occasion$subround))
    }
    return(paste("period", period))
  }
  pairs <- grid_pairs(schedule)
  if (identical(which(pairs$period %in% period), sort(occasion$occasion))) {
    unique_period <- unique(period)
    return(paste(
      if (length(unique_period) == 1L) "period" else "periods",
      occasion_span(unique_period)
    ))
  }
  paste0(
    "period.subround ",
    paste(paste0(period, ".", occasion$subround), collapse = ", ")
  )
}

#' @rdname print.samplyr
#' @export
format.frame_stack <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  frames <- stack_frame_table(x, rows = TRUE)
  c(
    stack_title(x, width),
    "",
    fmt_table(frames, indent = 0L, align = stack_align(frames), width = width),
    "",
    fmt_kv_block(
      c(
        list(list(label = "overlap", items = stack_overlap_text(x))),
        stack_overlap_entries(attr(x, "overlaps"))
      ),
      indent = 0L,
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.frame_stack <- function(x, ...) {
  print_formatted(x, ...)
}

#' @rdname print.samplyr
#' @export
format.frame_stack_design <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  frames <- stack_frame_table(x, rows = FALSE)
  overlap <- stack_overlap_entries(attr(x, "overlaps"))
  if (length(overlap) > 0L) {
    # Without a row count, the line of the overlap values has the label.
    overlap[[1L]]$label <- "overlap"
  }
  unverified <- names(x)[vapply(
    x,
    function(component) {
      info <- attr(component, "frame_info")
      is_null(info$fingerprint) && is_null(info$fingerprints)
    },
    logical(1)
  )]
  c(
    stack_title(x, width),
    "",
    fmt_table(frames, indent = 0L, align = stack_align(frames), width = width),
    if (length(overlap) > 0L) {
      c("", fmt_kv_block(overlap, indent = 0L, width = width))
    },
    if (length(unverified) > 0L) {
      c(
        "",
        "Receipt",
        fmt_kv_block(
          list(list(
            label = "fingerprint",
            items = if (length(unverified) == length(x)) {
              "none (frames not verified on replay)"
            } else {
              paste0(
                "none for ",
                paste(unverified, collapse = ", "),
                " (not verified on replay)"
              )
            }
          )),
          width = width
        )
      )
    }
  )
}

#' @rdname print.samplyr
#' @export
print.frame_stack_design <- function(x, ...) {
  print_formatted(x, ...)
}

#' The title line of a frame stack, with its frames and key
#' @noRd
stack_title <- function(x, width, rows = NULL) {
  n <- length(x)
  fmt_anchor(
    "Frame stack",
    paste(
      c(
        paste(n, if (n == 1L) "frame" else "frames"),
        if (!is_null(rows)) paste(fmt_count(rows), "rows"),
        paste("key", stack_key_text(attr(x, "key")))
      ),
      collapse = ", "
    ),
    width
  )
}

#' The key columns of a stack, joined so the title reads unambiguously
#' @noRd
stack_key_text <- function(key) {
  if (length(key) < 2L) {
    return(key)
  }
  paste(
    paste(utils::head(key, -1L), collapse = ", "),
    "and",
    utils::tail(key, 1L)
  )
}

#' One row per frame: its name, rows, membership column and seed
#'
#' A saved design has no rows, and its seed is read from the receipt.
#' @noRd
stack_frame_table <- function(x, rows = TRUE) {
  membership <- attr(x, "membership")
  seeds <- vapply(
    x,
    function(component) {
      seed <- if (rows) {
        attr(component, "seed")
      } else {
        attr(component, "execution")$seed
      }
      if (is_null(seed)) "none" else as.character(seed)
    },
    character(1),
    USE.NAMES = FALSE
  )
  out <- data.frame(frame = names(x), stringsAsFactors = FALSE)
  if (rows) {
    out$rows <- fmt_count(vapply(x, nrow, integer(1), USE.NAMES = FALSE))
  }
  out$membership <- unname(as.character(membership[names(x)]))
  out$seed <- seeds
  out
}

#' Left-aligned names, right-aligned numbers
#' @noRd
stack_align <- function(frames) {
  ifelse(names(frames) %in% c("rows", "seed"), "right", "left")
}

#' The sampled rows a membership column places in more than one frame
#' @noRd
stack_overlap_text <- function(x) {
  membership <- attr(x, "membership")
  n_rows <- sum(vapply(x, nrow, integer(1)))
  n_overlap <- sum(vapply(
    x,
    function(component) {
      m <- frame_component_membership(component, membership)
      sum(rowSums(m, na.rm = TRUE) > 1L)
    },
    integer(1)
  ))
  if (n_overlap == 0L) {
    paste("none among the", fmt_count(n_rows), "sampled rows")
  } else {
    paste0(
      fmt_count(n_overlap),
      "/",
      fmt_count(n_rows),
      " rows in more than one frame"
    )
  }
}

#' The lines of the overlap block that describe declared or computed values
#' @noRd
stack_overlap_entries <- function(overlaps) {
  if (is_null(overlaps)) {
    return(list())
  }
  chances <- if (is_resolved_overlaps(overlaps)) {
    if (any(overlaps$expectation_quality == "approximate")) {
      "targets computed from the registers, approximate probabilities accepted"
    } else {
      paste(overlaps$scale, "computed from the registers")
    }
  } else {
    paste(overlaps$scale, "declared in", paste(overlaps$cols, collapse = ", "))
  }
  n_uncovered <- overlaps$n_uncovered %||% 0L
  hits <- names(which(overlaps$expectation_kind == "expected_hits"))
  c(
    list(list(label = "", items = chances)),
    if (n_uncovered > 0L) {
      list(list(
        label = "uncovered",
        items = paste(
          fmt_count(n_uncovered),
          if (n_uncovered == 1) "register unit" else "register units",
          "with probability 0 in every frame"
        )
      ))
    },
    if (length(hits) > 0L) {
      list(list(
        label = "hits",
        items = paste(
          "expected numbers of hits for",
          paste(hits, collapse = ", ")
        )
      ))
    }
  )
}

#' @rdname print.samplyr
#' @export
format.rotation_program <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  n_selections <- length(x$selections)
  n_periods <- length(unique(x$occasions$period))
  meta <- paste(
    c(
      paste(n_selections, plural_suffix(n_selections, "selection")),
      paste(n_periods, plural_suffix(n_periods, "period")),
      if (any(x$occasions$subround > 1L)) {
        paste(nrow(x$occasions), "subrounds")
      }
    ),
    collapse = ", "
  )
  schedule <- x$schedule
  nms <- names(x$selections)
  table <- data.frame(
    selection = nms,
    rows = fmt_count(vapply(x$selections, nrow, integer(1), USE.NAMES = FALSE)),
    panels = vapply(nms, function(nm) as.character(x$panels[[nm]]), ""),
    entry = vapply(nms, function(nm) as.character(x$entry_period[[nm]]), ""),
    active = vapply(
      nms,
      function(nm) {
        live <- schedule$period[schedule$selection == nm & schedule$active]
        if (length(live) == 0L) "none" else occasion_span(unique(live))
      },
      ""
    ),
    stringsAsFactors = FALSE
  )
  c(
    fmt_anchor("Rotation program", meta, width),
    "",
    fmt_table(
      table,
      indent = 0L,
      align = c("left", "right", "right", "right", "left"),
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.rotation_program <- function(x, ...) {
  print_formatted(x, ...)
}

#' @rdname print.samplyr
#' @export
format.rotation_occasion <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  sub <- attr(x, "subround")
  # A program with subrounds names subround 1 too.
  meta <- paste0(
    "period ",
    attr(x, "period"),
    if (!is_null(sub) && (sub > 1L || isTRUE(attr(x, "n_subrounds") > 1L))) {
      paste0(", subround ", sub)
    }
  )
  title <- fmt_anchor("Rotation occasion", meta, width)
  if (length(x) == 0L) {
    return(c(title, "", "No selection is active at this occasion."))
  }
  table <- data.frame(
    selection = names(x),
    rows = fmt_count(vapply(x, nrow, integer(1), USE.NAMES = FALSE)),
    panels = vapply(
      x,
      function(s) {
        paste(sample_occasion(s)$active_panels, collapse = ", ")
      },
      "",
      USE.NAMES = FALSE
    ),
    stringsAsFactors = FALSE
  )
  c(
    title,
    "",
    fmt_table(
      table,
      indent = 0L,
      align = c("left", "right", "left"),
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.rotation_occasion <- function(x, ...) {
  print_formatted(x, ...)
}

#' @rdname print.samplyr
#' @export
format.shared_sample_design <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  spec <- attr(x, "transformation")
  within <- switch(
    spec$within$mode,
    cluster = spec$within$col,
    extended = paste(spec$within$col, "(extended)"),
    singleton = "none, each target unit is its own cluster"
  )
  multiplicity <- spec$multiplicity
  denominator <- switch(
    multiplicity$mode,
    complete_links = "complete links",
    weighted_links = paste0(
      "weighted links, ",
      multiplicity$col,
      " over ",
      multiplicity$total_col
    ),
    complete_weighted_links = paste0(
      "complete weighted links, ",
      multiplicity$col
    ),
    supplied = paste("supplied per target in", multiplicity$col)
  )
  receipt <- format_receipt(x, width)
  c(
    "Shared weight design",
    "",
    fmt_kv_block(
      list(
        list(label = "source", items = key_pairs(spec$by)),
        list(label = "targets", items = key_pairs(spec$to)),
        list(label = "within", items = within),
        list(label = "multiplicity", items = denominator)
      ),
      indent = 0L,
      width = width
    ),
    if (length(receipt) > 0L) c("", receipt)
  )
}

#' @rdname print.samplyr
#' @export
print.shared_sample_design <- function(x, ...) {
  print_formatted(x, ...)
}

#' Key columns as a join writes them, `a = b` when the names differ
#' @noRd
key_pairs <- function(by) {
  left <- names(by) %||% unname(by)
  left[!nzchar(left)] <- unname(by)[!nzchar(left)]
  ifelse(left == unname(by), left, paste(left, "=", unname(by)))
}

#' @rdname print.samplyr
#' @export
format.samplyr_overlap_spec <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  c(
    paste0("Declared overlaps (", x$scale, ")"),
    "",
    fmt_kv_block(
      lapply(names(x$cols), function(nm) {
        list(label = nm, items = unname(x$cols[[nm]]))
      }),
      indent = 0L,
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.samplyr_overlap_spec <- function(x, ...) {
  print_formatted(x, ...)
}

#' @rdname print.samplyr
#' @export
format.samplyr_exante_overlap_spec <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  n <- length(x$frames)
  c(
    paste0("Ex-ante overlaps (", n, " ", plural_suffix(n, "register"), ")"),
    "",
    fmt_kv_block(
      c(
        list(
          list(label = "frames", items = names(x$frames)),
          list(label = "by", items = key_pairs(x$by))
        ),
        if (isTRUE(x$allow_approximate)) {
          list(list(label = "approximation", items = "allowed"))
        }
      ),
      indent = 0L,
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.samplyr_exante_overlap_spec <- function(x, ...) {
  print_formatted(x, ...)
}

#' Append a plural "s" to a word, optionally after a count
#' @noRd
plural_suffix <- function(n, word) {
  paste0(word, if (n == 1) "" else "s")
}

#' The sampling units of the nearest earlier clustered stage
#'
#' A later stage's `n` and `frac` apply within each unit selected at that
#' stage, so the print shows "per ea_id". NULL at stage 1, or with no clustered
#' ancestor.
#' @noRd
nearest_parent_units <- function(design, stage_idx) {
  if (is_null(design) || stage_idx <= 1L) {
    return(NULL)
  }
  for (k in rev(seq_len(stage_idx - 1L))) {
    vars <- declared_cluster_vars(design$stages[[k]]$clusters)
    if (length(vars) > 0L) {
      return(vars)
    }
  }
  NULL
}

#' @rdname print.samplyr
#' @export
format.samplyr_design_comparison <- function(x, ...) {
  rlang::check_dots_empty()
  width <- fmt_width()
  approximate <- identical(x$expectation_quality, "approximate")
  kind <- x$expectation_kind
  what <- comparison_subject(x$level, kind, approximate)
  verdict <- switch(
    x$verdict,
    agree = paste(what, "agree on this frame."),
    differ = paste(what, "differ on this frame."),
    unresolved = paste(what, "could not be compared in full on this frame.")
  )
  out <- c("Design comparison", fmt_wrap_prose(verdict, width = width))
  if (approximate) {
    out <- c(
      out,
      fmt_wrap_prose(
        "Both designs use methods that meet these targets only approximately.",
        width = width
      )
    )
  }
  spec <- comparison_spec_rows(
    x$specification,
    kind = if (!anyNA(kind) && kind[["x"]] != kind[["y"]]) kind
  )
  checks <- x$checks
  staged <- checks[!is.na(checks$stage), , drop = FALSE]
  whole <- checks[is.na(checks$stage), , drop = FALSE]
  cols <- comparison_columns(
    if (identical(x$level, "expectations")) staged else checks,
    spec,
    width
  )
  if (identical(x$level, "expectations")) {
    out <- c(out, "", format_expectation_checks(x, whole, width))
  } else if (nrow(whole) > 0L) {
    out <- c(
      out,
      "",
      comparison_header("Design", cols),
      format_comparison_rows(whole, cols, width)
    )
  }
  for (k in unique(staged$stage)) {
    rows <- staged[staged$stage == k, , drop = FALSE]
    rows$note <- lapply(
      seq_len(nrow(rows)),
      function(i) comparison_note(rows[i, ], x$pools, spec)
    )
    out <- c(
      out,
      "",
      comparison_header(paste("Stage", k), cols),
      format_comparison_rows(rows, cols, width)
    )
  }
  if (nrow(spec) > 0L) {
    out <- c(
      out,
      "",
      "Outside the verdict",
      format_comparison_rows(spec, cols, width)
    )
  }
  out
}

#' @rdname print.samplyr
#' @export
print.samplyr_design_comparison <- function(x, ...) {
  print_formatted(x, ...)
}

#' What the verdict of a comparison is about
#' @noRd
comparison_subject <- function(level, kind, approximate) {
  if (identical(level, "allocation")) {
    "Allocations"
  } else if (all(kind == "inclusion_probability")) {
    if (approximate) {
      "First-order inclusion probability targets"
    } else {
      "First-order inclusion probabilities"
    }
  } else if (all(kind == "expected_hits")) {
    if (approximate) "Expected hit targets" else "Expected hits"
  } else if (approximate) {
    "First-order expectation targets"
  } else {
    "First-order expectations"
  }
}

#' The widths of the label, `x` and `y` columns, shared by the stage
#' tables and the block outside the verdict
#'
#' `fits` is `FALSE` when the columns do not fit the width, and each row then
#' prints its two values on separate lines.
#' @noRd
comparison_columns <- function(staged, spec, width) {
  labels <- c(
    sprintf("Stage %d", stats::na.omit(staged$stage)),
    paste0("  ", c(staged$check, spec$check))
  )
  value <- function(v) ifelse(is.na(v), "", v)
  label_w <- max(fmt_display_width(c(
    labels,
    if (anyNA(staged$stage)) "Design"
  )))
  x_w <- max(fmt_display_width(c("x", value(staged$x), value(spec$x))))
  y_w <- max(fmt_display_width(c("y", value(staged$y), value(spec$y))))
  status_w <- max(c(0L, fmt_display_width(staged$status)))
  list(
    label = label_w,
    x = x_w,
    y = y_w,
    fits = label_w + x_w + y_w + status_w + 6L <= width
  )
}

#' The heading row of a stage table
#' @noRd
comparison_header <- function(title, cols) {
  if (!cols$fits) {
    return(title)
  }
  fmt_trim_right(paste0(
    fmt_pad_right(title, cols$label),
    "  ",
    fmt_pad_right("x", cols$x),
    "  y"
  ))
}

#' Rows of label, `x`, `y` and status, each followed by its note
#'
#' A row with no values, such as a check that did not run or a check of the
#' whole design, prints its status in the value columns.
#' @noRd
format_comparison_rows <- function(rows, cols, width) {
  value <- function(v) if (is.na(v)) "" else fmt_escape_text(v)
  note_indent <- cols$label + 2L
  out <- character(0)
  for (i in seq_len(nrow(rows))) {
    label <- paste0("  ", rows$check[[i]])
    status <- rows$status[[i]] %||% NA_character_
    x <- value(rows$x[[i]])
    y <- value(rows$y[[i]])
    no_values <- !nzchar(x) && !nzchar(y) && !is.na(status)
    if (no_values) {
      line <- paste0(fmt_pad_right(label, cols$label), "  ", status)
    } else if (cols$fits) {
      line <- paste0(
        fmt_pad_right(label, cols$label),
        "  ",
        fmt_pad_right(x, cols$x),
        "  ",
        if (is.na(status)) y else paste0(fmt_pad_right(y, cols$y), "  ", status)
      )
    } else {
      line <- c(
        if (is.na(status)) label else paste0(label, "  ", status),
        fmt_kv_block(
          list(list(label = "x", items = x), list(label = "y", items = y)),
          indent = 4L,
          width = width
        )
      )
      note_indent <- 4L
    }
    note <- if ("note" %in% names(rows)) rows$note[[i]] else character(0)
    if (identical(status, "unresolved") && "detail" %in% names(rows)) {
      note <- rows$detail[[i]]
    }
    note <- note[!is.na(note) & nzchar(note)]
    out <- c(
      out,
      fmt_trim_right(line),
      unlist(lapply(
        fmt_escape_text(note),
        fmt_wrap_prose,
        indent = note_indent,
        width = width
      ))
    )
  }
  out
}

#' The lines under a check row that report where two designs differ
#'
#' A row that agrees, or did not run, has none.
#' @noRd
comparison_note <- function(row, pools, spec) {
  if (!identical(row$status, "differ")) {
    return(character(0))
  }
  switch(
    row$check,
    units = "formed from different rows",
    pools = {
      split <- sub(
        "^The stage has [0-9,]+ pools? in x and [0-9,]+ in y[.] *",
        "",
        row$detail
      )
      split <- gsub("[.] (The pool|Split)", ", \\L\\1", split, perl = TRUE)
      split <- sub("^(The pool|Split)", "\\L\\1", split, perl = TRUE)
      sub("[.]$", "", split)
    },
    targets = {
      stage_pools <- pools[pools$stage == row$stage, , drop = FALSE]
      differ <- !stage_pools$agree
      same_take <- (stage_pools$n_target_x == stage_pools$n_target_y) %in% TRUE
      labels <- stage_pools$pool_key[differ]
      labels <- labels[!is.na(labels)]
      where <- if (length(differ) > 1L) {
        paste0(
          fmt_count(sum(differ)),
          "/",
          fmt_count(length(differ)),
          " pools differ",
          if (length(labels) > 0L) paste0(": ", format_label_sample(labels))
        )
      }
      why <- if (all(same_take[differ])) {
        listed <- any(spec$stage == row$stage & spec$aspect == "reserve")
        if (row$stage == 1L) {
          paste(
            "the sample sizes agree, but the",
            if (listed) "lists have" else "expected sizes are",
            fmt_count(round(sum(stage_pools$n_expected_x), 2)),
            "units in x and",
            fmt_count(round(sum(stage_pools$n_expected_y), 2)),
            "in y"
          )
        } else if (listed) {
          "the sample sizes agree, but the lists differ"
        } else {
          "the sample sizes agree, but the expected sizes differ"
        }
      }
      c(where, why)
    },
    character(0)
  )
}

#' The checks of the expectation level, from the stored unit table
#' @noRd
format_expectation_checks <- function(x, checks, width) {
  units <- x$units
  failed <- checks[checks$status %in% c("unresolved", "not_run"), ]
  if (nrow(failed) > 0L || is_null(units) || nrow(units) == 0L) {
    rows <- checks
    rows$x <- NA_character_
    rows$y <- NA_character_
    cols <- list(label = max(fmt_display_width(paste0("  ", rows$check))))
    return(c("Expectations", format_comparison_rows(rows, cols, width)))
  }
  e_x <- units$expectation_x
  e_y <- units$expectation_y
  uncovered <- (e_x > 0) != (e_y > 0)
  compared <- !uncovered
  differ <- sum(!units$agree[compared])
  positive <- e_x > 0 & e_y > 0
  largest <- paste0(
    format(max(c(0, units$abs_diff[compared])), digits = 3),
    " absolute",
    if (any(positive)) {
      paste0(
        ", ",
        format(max(units$rel_diff, na.rm = TRUE), digits = 3),
        " relative"
      )
    }
  )
  coverage_label <- setdiff(checks$check, "expectations")
  labels <- character(0)
  coverage <- if (!any(uncovered)) {
    "agree"
  } else {
    key_cols <- setdiff(
      names(units),
      c("expectation_x", "expectation_y", "abs_diff", "rel_diff", "agree")
    )
    labels <- key_labels(units[uncovered, , drop = FALSE], key_cols)
    c(
      paste(
        fmt_count(sum(uncovered)),
        if (sum(uncovered) == 1) "unit" else "units",
        "zero in one design only"
      ),
      paste(
        fmt_count(sum(uncovered & e_x <= 0)),
        "in x and",
        fmt_count(sum(uncovered & e_y <= 0)),
        "in y"
      )
    )
  }
  label_w <- max(fmt_display_width(c("differ", "largest", coverage_label)))
  c(
    "Expectations",
    fmt_kv_block(
      list(
        list(
          label = "differ",
          items = paste0(
            fmt_count(differ),
            "/",
            fmt_count(sum(compared)),
            " units"
          )
        ),
        list(label = "largest", items = largest),
        list(label = coverage_label, items = coverage)
      ),
      label_width = label_w + 2L,
      width = width
    ),
    if (length(labels) > 0L) {
      fmt_wrap_prose(
        fmt_escape_text(format_label_sample(labels)),
        indent = label_w + 4L,
        width = width
      )
    }
  )
}

#' The settings outside the verdict that differ, one row each
#'
#' Rows have `check` (the aspect, with its stage when the designs have
#' several), `x`, `y` and a `note`. An unset value is printed as `none`, and
#' a vector without its `c()`. `kind` adds the kinds of expectation when they
#' differ.
#' @noRd
comparison_spec_rows <- function(spec, kind = NULL) {
  empty <- tibble::tibble(
    stage = integer(),
    aspect = character(),
    check = character(),
    x = character(),
    y = character(),
    status = character(),
    note = character()
  )
  if (is_null(spec) || nrow(spec) == 0L) {
    spec <- empty[c("stage", "aspect", "x", "y", "status")]
  }
  notes <- vapply(
    seq_len(nrow(spec)),
    function(i) {
      if (identical(spec$status[[i]], "proportional")) {
        "proportional on this frame"
      } else if (identical(spec$aspect[[i]], "control")) {
        unspread_sort_note(spec, i)
      } else {
        ""
      }
    },
    character(1)
  )
  several <- length(unique(spec$stage)) > 1L
  as_shown <- function(v) {
    v <- ifelse(is.na(v), "none", v)
    sub("^c\\((.*)\\)$", "\\1", v)
  }
  keep <- spec$status != "same"
  rows <- tibble::tibble(
    stage = spec$stage[keep],
    aspect = spec$aspect[keep],
    check = if (several) {
      paste("stage", spec$stage[keep], spec$aspect[keep])
    } else {
      spec$aspect[keep]
    },
    x = as_shown(spec$x[keep]),
    y = as_shown(spec$y[keep]),
    status = rep(NA_character_, sum(keep)),
    note = notes[keep]
  )
  if (!is_null(kind)) {
    rows <- tibble::add_row(
      rows,
      stage = NA_integer_,
      aspect = "kind",
      check = "kind",
      x = kind[["x"]],
      y = kind[["y"]],
      status = NA_character_,
      note = ""
    )
  }
  rows
}

#' A note naming the methods of a stage that a sort does not spread
#'
#' Only systematic and sequential selection spread the sample over the sorted
#' variables (the "Control sorting" section of `draw()`).
#' @noRd
unspread_sort_note <- function(spec, i) {
  stage <- spec$stage[[i]]
  method_row <- spec[spec$stage == stage & spec$aspect == "method", ]
  methods <- c(
    if (!is.na(spec$x[[i]])) method_row$x,
    if (!is.na(spec$y[[i]])) method_row$y
  )
  methods <- unique(setdiff(
    methods,
    c(systematic_methods, "pps_chromy")
  ))
  if (length(methods) == 0L) {
    return("")
  }
  paste0(
    "the sort does not spread a ",
    paste(methods, collapse = " or "),
    " sample"
  )
}

#' Whether a digest is a subset such as `digest["frames"]`, which keeps the
#' class
#' @noRd
is_partial_digest <- function(x) {
  length(x$stages) == 0L || is_null(x$status)
}

#' @rdname print.samplyr
#' @export
format.samplyr_frame_digest <- function(x, ...) {
  rlang::check_dots_empty()
  if (is_partial_digest(x)) {
    return(format(unclass(x)))
  }
  column <- function(f, type) vapply(x$stages, f, type)
  previewed <- all(
    x$stages[[1]]$pools$chance_status %in% "design_resolved"
  )
  hits <- column(function(s) s$chance_kind == "expected_hits", logical(1))
  table <- data.frame(
    stage = column(function(s) as.character(s$stage_id), ""),
    level = column(function(s) s$unit_level, ""),
    pools = column(function(s) fmt_count(nrow(s$pools)), ""),
    units = column(function(s) fmt_count(sum(s$pools$N)), ""),
    selected = column(function(s) fmt_count(sum(s$pools$n_realized)), ""),
    values = paste0(
      ifelse(hits, "expected hits", "inclusion probabilities"),
      ", ",
      column(function(s) s$probabilities, "")
    )
  )
  right <- c("pools", "units", "selected")
  if (previewed) {
    table$selected <- NULL
  }
  width <- fmt_width()
  source <- if (previewed) {
    "Computed from a design and a frame, without a selection."
  } else {
    paste0("Recorded by execute(), status \"", x$status, "\".")
  }
  c(
    "Frame digest",
    fmt_wrap_prose(source, width = width),
    "",
    fmt_table(
      table,
      align = ifelse(names(table) %in% right, "right", "left"),
      width = width
    ),
    "",
    fmt_wrap_prose(
      "frame_summary() returns a table of the stages.",
      width = width
    )
  )
}

#' @rdname print.samplyr
#' @export
print.samplyr_frame_digest <- function(x, ...) {
  rlang::check_dots_empty()
  if (is_partial_digest(x)) {
    print(unclass(x))
    return(invisible(x))
  }
  print_formatted(x)
}
