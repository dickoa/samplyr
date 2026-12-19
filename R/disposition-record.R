## Recording the units a stage could not field

#' Units a stage could not field
#'
#' An enumeration area that local authorities refuse, that insecurity
#' closes or that the team cannot reach has no listing, so no households
#' can be drawn in it. Dropping it from the sample loses its weight, and
#' `on_empty` would count it as verified empty, which biases totals down.
#' samplyr keeps such a unit in the sample with its code and its weight, so
#' that the analysis can adjust for it. The adjustment is done at
#' estimation, as for households that do not respond.
#'
#' # Workflow
#'
#' Execute the stages down to the one whose units were fielded, join the
#' code of each unit from the field report, and record the codes:
#'
#' ```r
#' eas <- execute(design, bfa_eas, stages = 1, seed = 1)
#' eas <- dplyr::left_join(eas, ea_report, by = "ea_id")
#' recorded <- execute(eas, response_status = ea_result,
#'                     unit_size = households)
#' sample <- execute(recorded, listing, seed = 2)
#' ```
#'
#' The recorded sample contains the units coded 1 with their weights unchanged,
#' and keeps the others for the export. The next stage is drawn in the units
#' coded 1. Supply listing rows for the units coded 1. A unit without a code
#' that is missing from the listing still stops [execute()] with an error.
#' [summary()] prints the share of eligible units that were fielded, a ratio of
#' totals over the stage, under the name of the svyplan argument for that stage,
#' such as `resp_rate_1`, for the plan of the next round. It lists the pools
#' left with fewer than two fielded units, and the object it returns contains
#' the share of each pool.
#'
#' `unit_size` names the column that counts the final units of each unit,
#' such as the households of an EA. It is read on the units not fielded
#' only, to compute their weight in the export. Name it even when the stage
#' is drawn with probabilities proportional to a size, because a measure
#' of size is not always a count of final units.
#'
#' # Codes
#'
#' The codes are those of [reserve_lists]: AAPOR final dispositions read by
#' their leading digit, or the words `"interview"`, `"noninterview"`,
#' `"unknown"` and `"ineligible"`. Every unit of the stage requires a code,
#' and the rows of a unit must have the same code.
#'
#' | Code | Use for a unit of a stage                       |
#' |------|-------------------------------------------------|
#' | 1    | fielded                                         |
#' | 2    | eligible and not fielded                        |
#' | 3    | not reached, with eligibility unknown           |
#' | 4    | verified to have no final units                 |
#'
#' Code 2 is for an area closed by insecurity or refused by local authorities,
#' and code 4 for an area with no dwellings left. An area exists by
#' construction, so an EA that was not reached is coded 2, as in the cluster
#' response rate of the DHS program (ICF 2012). Code 3 is for units whose status
#' can remain unknown, such as a school never confirmed to be open.
#'
#' # Export
#'
#' Once the last stage is drawn, [as_svydesign()] exports every stage of the
#' sample, and [as_svrepdesign()] replicates it by ultimate clusters. Before
#' the last stage is drawn, both stop with an error. A sample in which every
#' unit was fielded is exported as if it had not been recorded.
#' Each unit coded 2, 3 or 4 is exported as one row with its frame columns
#' and its code, at its weight through its stage times its `unit_size`. The
#' columns of later stages and of joined outcomes are `NA`. A unit of the
#' first stage is a separate primary unit in its stratum, and a unit of a
#' later stage is in its primary unit. At the stages below its own, the row
#' is one unit selected out of one, and adds no variance. A unit selected
#' with certainty is a separate census stratum, with no first-stage variance,
#' and has its full weight in every replicate.
#'
#' The linearized variance does not include the variation due to
#' nonresponse, so it tends to be too small when a large share of the units
#' of a stage is selected and many are not fielded. `stages = 1` gives the
#' ultimate-cluster variance ([as_svydesign()]).
#'
#' Until an adjustment moves it, the weight of those rows is left out of
#' estimates, which require `na.rm = TRUE`. The export warns of each pool
#' where no unit was fielded. With replicate weights,
#' [svrep::redistribute_weights()] moves that weight to the fielded units
#' of a weighting class in every replicate. Each class must contain fielded
#' units with a positive weight in the full sample and in every replicate,
#' or the weight of the class is lost. A unit coded 4 is neither reduced nor
#' increased, and keeps its weight.
#'
#' # Several stages
#'
#' Each stage above the last can be recorded once, before the next stage
#' is drawn. The codes of each stage are kept in a separate column, and the
#' adjustment is applied one stage at a time from the top. A unit drawn
#' more than once with replacement is coded for each hit. The last stage is
#' not recorded, because its rows remain in the sample with their codes, as
#' described in `vignette("survey-analysis")`.
#'
#' While a unit is not fielded, the `"rwyb"`, `"mrbbootstrap"` and
#' generalized replicates are not available, because they replicate every
#' stage and do not support a unit without rows at the stages below it.
#' For the same reason an occasion, [share_weights()], [stack_frames()] and
#' [varcomp()] stop with an error. When every unit was fielded, they run as
#' on a sample that was not recorded. [variance_estimators()] reports the
#' replicate types available. [execute()] does not record a sample drawn
#' in panels, and draws no panels in a recorded sample.
#'
#' Replicates drawn with `reps` below the recorded stage keep the record,
#' and a replicate kept with `dplyr::filter(sample, .replicate == r)` is
#' exported with it. A new phase can be drawn from a recorded sample, such
#' as a subsample of its households, but it cannot be exported while a
#' unit is not fielded, as [variance_estimators()] reports before the
#' draw.
#'
#' [write_design()] records the codes and the sizes of the units not
#' fielded, and [replay_design()] rebuilds the recorded sample from them.
#' A size joined or corrected after the draw is therefore restored on those
#' units, the only ones whose size the export reads. A fielded unit has the
#' value of the frame, `NA` for a column joined after the draw, so join it
#' again before the analysis.
#'
#' A stage with a reserve is finalized from its codes instead
#' ([reserve_lists]). One sample can combine both, with units recorded at
#' one stage and a reserve finalized at a later stage.
#'
#' @references
#' ICF (2012). *Demographic and Health Survey Sampling and Household
#' Listing Manual*. MEASURE DHS, ICF International.
#'
#' @seealso [execute()] for `response_status` and `unit_size`,
#'   [reserve_lists] for a stage that substitutes, [as_svrepdesign()] for
#'   export.
#'
#' For the weighting classes of the adjustment, the check of the
#' replicates before it, and the adjustment over several stages, see
#' [Recording the EAs not reached](https://www.stats4d.com/sampling-design-r-book/chapters/16-excluded-areas.html#sec-eas-not-reached)
#' in the book *Survey Sampling Design with R*.
#'
#' @examples
#' design <- sampling_design() |>
#'   add_stage(label = "EA") |>
#'     stratify_by(region) |>
#'     cluster_by(ea_id) |>
#'     draw(n = 4, method = "pps_brewer", mos = households) |>
#'   add_stage(label = "Household") |>
#'     draw(n = 10)
#' frame <- bfa_eas[bfa_eas$households >= 10, ]
#' eas <- execute(design, frame, stages = 1, seed = 2026)
#'
#' ## The field report: one EA refused, one closed by insecurity
#' eas$ea_result <- "interview"
#' eas$ea_result[c(3, 17)] <- "noninterview"
#' recorded <- execute(eas, response_status = ea_result,
#'                     unit_size = households)
#' summary(recorded)
#'
#' ## The listing contains the fielded EAs only
#' fielded <- as.data.frame(recorded)
#' listing <- data.frame(ea_id = rep(fielded$ea_id, fielded$households))
#' set.seed(1)
#' listing$members <- 1 + rpois(nrow(listing), 4)
#' households <- execute(recorded, listing, seed = 2027)
#'
#' ## Fielded EAs in each class of the adjustment, at least two each
#' table(recorded$region)
#'
#' if (requireNamespace("svrep", quietly = TRUE)) {
#'   rep <- as_svrepdesign(households, type = "bootstrap", replicates = 50)
#'   rep <- svrep::redistribute_weights(
#'     rep,
#'     reduce_if = ea_result %in% "noninterview",
#'     increase_if = ea_result %in% "interview",
#'     by = "region"
#'   )
#'   survey::svytotal(~members, rep, na.rm = TRUE)
#' }
#'
#' @family reference topics
#' @name units_not_fielded
NULL

#' Record the final disposition of the units of a stage without a reserve
#'
#' The route of `execute(sample, response_status = col, unit_size = size)` on
#' a sample whose last executed stage has no reserve. The units coded 1 are
#' kept, the others are stored in the metadata for the export, and every
#' weight is unchanged.
#' @noRd
record_dispositions <- function(
  sample,
  column,
  unit_size,
  call = caller_env()
) {
  design <- get_design(sample)
  executed <- get_stages_executed(sample)
  k <- max(executed)
  if (
    !is_null(sample_occasion(sample)) || !is_null(sample_panel_record(sample))
  ) {
    abort_samplyr(
      c(
        "Units not fielded cannot be recorded in a sample drawn in panels.",
        "i" = "A unit not fielded at one occasion of a rotation is not
               supported yet."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (is_tbl_sample(sample_prev_phase(sample)$sample)) {
    abort_samplyr(
      c(
        "Units not fielded cannot be recorded in a second phase.",
        "i" = "For a single-phase export, record the units on the sample in
               which they were drawn, before the next stage is drawn. For a
               two-phase analysis, keep the field codes and adjust for
               nonresponse at estimation."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (k >= length(design$stages)) {
    abort_samplyr(
      c(
        "Units not fielded can be recorded only at a stage above the last
         stage.",
        "x" = "Stage {k} is the last stage of the design.",
        "i" = "Keep its rows with their codes and adjust for nonresponse in
               the analysis, as described in
               {.code vignette(\"survey-analysis\")}."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (!is_null(sample_dispositions(sample)[[as.character(k)]])) {
    abort_samplyr(
      c(
        "The units of stage {k} are already recorded.",
        "i" = "A stage is recorded once. To record it again, record the
               sample in which it was drawn."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (is_null(unit_size)) {
    abort_samplyr(
      c(
        "{.arg unit_size} is required to record stage {k}, which has no
         reserve.",
        "i" = "{.arg unit_size} names the column that counts the final units
               of each unit of the stage, such as the households of an EA.
               It is used to weight the units not fielded in the export."
      ),
      class = "samplyr_error_execute_argument",
      call = call
    )
  }
  if (!unit_size %in% names(sample)) {
    abort_samplyr(
      "{.arg unit_size} names {.field {unit_size}}, which is not a column of
       the sample.",
      class = "samplyr_error_execute_argument",
      call = call
    )
  }
  parsed <- reserve_outcome_category(sample[[column]])
  record_disposition_codes(
    sample,
    k,
    parsed,
    column = column,
    column_type = reserve_status_type(sample[[column]]),
    unit_size = unit_size,
    call = call
  )
}

#' The units of a stage, one entry per row
#'
#' A unit is a cluster of the stage inside its realized parent, each of its
#' draws separately, or a row when the stage is not clustered. Its pool is the
#' stage's strata inside that parent.
#' @noRd
disposition_unit_index <- function(data, design, k) {
  index <- reserve_pool_index(data, design, k)
  vars <- intersect(
    c(
      index$vars,
      design$stages[[k]]$clusters$vars %||% character(0),
      stage_column("draw", k)
    ),
    names(data)
  )
  clustered <- length(design$stages[[k]]$clusters$vars %||% character(0)) > 0
  index$unit <- if (clustered) {
    vctrs::vec_group_id(data[vars])
  } else {
    seq_len(nrow(data))
  }
  index$unit_vars <- vars
  index
}

#' Record a sample's units from outcome categories, one per row
#'
#' Shared by `execute(sample, response_status = col, unit_size = size)` and
#' by replay, which reads the categories back from the receipt.
#' @noRd
record_disposition_codes <- function(
  sample,
  k,
  parsed,
  column,
  column_type,
  unit_size,
  call = caller_env()
) {
  sample <- normalize_extracted_replicate(sample)
  design <- get_design(sample)
  data <- as.data.frame(sample)
  category <- parsed$category
  index <- disposition_unit_index(data, design, k)
  labels <- disposition_unit_labels(data, index)

  n_units <- max(c(index$unit, 0L))
  unit_row <- match(seq_len(n_units), index$unit)
  pairs <- vctrs::vec_unique(data.frame(unit = index$unit, code = category))
  mixed <- tabulate(pairs$unit, n_units) > 1L
  size <- data[[unit_size]]
  size_pairs <- vctrs::vec_unique(data.frame(unit = index$unit, size = size))
  varies <- tabulate(size_pairs$unit, n_units) > 1L
  unit_cat <- category[unit_row]
  lost <- !is.na(unit_cat) & unit_cat %in% 2:4
  unit_size_value <- size[unit_row]
  bad_size <- if (is.numeric(unit_size_value)) {
    lost &
      (is.na(unit_size_value) |
        !is.finite(unit_size_value) |
        unit_size_value < 0)
  } else {
    lost
  }
  bad_unit <- unique(index$unit[parsed$bad])
  problems <- list(
    codes = bad_unit,
    missing = setdiff(which(is.na(unit_cat) & !mixed), bad_unit),
    mixed = which(mixed),
    size = which(bad_size | (lost & varies))
  )
  problems <- problems[lengths(problems) > 0L]
  if (length(problems) > 0L) {
    abort_disposition_codes(problems, labels, unit_size, call = call)
  }

  keep <- (category == 1L)[seq_len(nrow(data))]
  held <- unit_row[lost]
  out <- data[keep, , drop = FALSE]
  rownames(out) <- NULL

  codes <- category[order(data$.sample_id)]
  # Sizes of the rows not fielded, kept so that a replay restores them.
  held_rows <- which(category %in% 2:4)
  sizes <- rep(NA_real_, nrow(data))
  sizes[held_rows] <- as.double(size[held_rows])
  meta <- attr(sample, "metadata")
  meta$modified <- NULL
  meta$n_selected <- nrow(out)
  meta$integrity <- sample_integrity_record(
    out,
    design,
    get_stages_executed(sample)
  )
  record <- list(
    stage = as.integer(k),
    codes = as.integer(codes),
    column = column,
    column_type = column_type,
    unit_size = unit_size,
    sizes = sizes[order(data$.sample_id)],
    pools = disposition_pools(index, unit_row, unit_cat),
    units = list(
      # The unit's own columns, one row per unit, without the sample's metadata.
      rows = tibble::as_tibble(lapply(
        data[unit_level_columns(
          data,
          index$unit,
          always = c(index$unit_vars, column, unit_size)
        )],
        vctrs::vec_slice,
        held
      )),
      pool = index$pool[held],
      code = unit_cat[lost]
    )
  )
  meta$dispositions[[as.character(k)]] <- record
  new_tbl_sample(
    out,
    design = design,
    stages_executed = get_stages_executed(sample),
    seed = attr(sample, "seed"),
    metadata = meta
  )
}

#' The columns that describe the units of a stage
#'
#' The columns with one value per unit, in their order. A frame with the rows
#' of the final units has other columns too, such as an outcome, which
#' describe those rows and not the unit.
#' @param unit The unit of each row, as integer ids from 1.
#' @param always Columns kept without the check, such as the unit's keys.
#' @noRd
unit_level_columns <- function(data, unit, always = character(0)) {
  nms <- names(data)
  kept <- nms %in% always | is_samplyr_column(nms)
  kept[!kept] <- columns_constant_within(data, nms[!kept], unit)
  nms[kept]
}

#' The columns that identify a unit of a stage within the sample
#' @noRd
unit_path_vars <- function(design, stage, data) {
  intersect(
    c(
      collect_ancestor_strata_vars(design, stage + 1L),
      collect_ancestor_cluster_vars(design, stage + 1L),
      draw_columns(seq_len(stage))
    ),
    names(data)
  )
}

#' Drop from the records the columns whose values a later register replaced
#'
#' A register of a later stage can contain a column under the name of a column
#' of the units above, with other values. In the sample that column then
#' describes the later stage, so a unit not fielded has no value for it.
#' @param parent,child The rows before and after the later stages.
#' @noRd
drop_replaced_columns <- function(records, parent, child, design) {
  lapply(records, function(record) {
    rows <- record$units$rows
    path <- intersect(
      unit_path_vars(design, record$stage, parent),
      names(child)
    )
    checked <- setdiff(
      intersect(names(rows), names(child)),
      c(path, record$column, record$unit_size)
    )
    checked <- checked[!is_samplyr_column(checked)]
    if (length(path) == 0L || length(checked) == 0L) {
      return(record)
    }
    at <- vctrs::vec_match(child[path], parent[path])
    same <- vapply(
      checked,
      function(v) {
        all(values_agree(child[[v]], vctrs::vec_slice(parent[[v]], at)))
      },
      logical(1)
    )
    record$units$rows <- rows[setdiff(names(rows), checked[!same])]
    record
  })
}

#' Counts of each pool's units by category, for the summary and the export
#' @noRd
disposition_pools <- function(index, unit_row, unit_cat) {
  pool <- index$pool[unit_row]
  n_pools <- length(index$labels)
  count <- function(code) {
    tabulate(pool[unit_cat == code], n_pools)
  }
  pools <- tibble::tibble(
    n_units = tabulate(pool, n_pools),
    n_worked = count(1L),
    n_nonworked = count(2L),
    n_unknown = count(3L),
    n_ineligible = count(4L)
  )
  list(keys = tibble::as_tibble(index$keys), counts = pools)
}

#' A label for each unit, from the columns that name it
#' @noRd
disposition_unit_labels <- function(data, index) {
  first <- match(seq_len(max(c(index$unit, 0L))), index$unit)
  vars <- index$unit_vars
  if (length(vars) == 0L) {
    return(paste0("row ", first))
  }
  keys <- data[first, vars, drop = FALSE]
  do.call(
    paste,
    c(lapply(vars, function(v) paste0(v, " = ", keys[[v]])), sep = ", ")
  )
}

#' Stop with an error for invalid codes or sizes, naming the units
#' @noRd
abort_disposition_codes <- function(
  problems,
  labels,
  unit_size,
  call = caller_env()
) {
  reasons <- c(
    codes = "Some values are neither a code from 1 to 4 nor one of
             \"interview\", \"noninterview\", \"unknown\" or \"ineligible\".",
    missing = "Some units have no code, but every unit of the stage
               requires a code.",
    mixed = "The rows of one unit have different codes.",
    size = "Some units not fielded have no usable {.field {unit_size}}: a
            missing, negative or non-numeric value, or one that varies
            within the unit."
  )
  bullets <- character(0)
  for (reason in names(problems)) {
    units <- labels[problems[[reason]]]
    shown <- cli_literal(utils::head(units, 5L))
    more <- length(units) - length(shown)
    bullets <- c(
      bullets,
      "x" = reasons[[reason]],
      stats::setNames(shown, rep(" ", length(shown))),
      if (more > 0L) {
        c(" " = paste0("and ", more, " more unit", if (more > 1L) "s"))
      }
    )
  }
  abort_samplyr(
    c("The response status codes cannot be recorded.", bullets),
    class = "samplyr_error_disposition_codes",
    call = call
  )
}

#' Apply a recorded disposition to a replayed sample
#' @noRd
replay_disposition <- function(sample, record, call = caller_env()) {
  if (is_null(record)) {
    return(sample)
  }
  k <- as.integer(unlist(record$stage))
  codes <- as.integer(unlist(record$codes))
  column <- unlist(record$column)
  size <- unlist(record$unit_size)
  sizes <- replay_disposition_sizes(record$sizes)
  ids <- sample$.sample_id
  held <- codes %in% 2:4
  if (
    length(codes) != nrow(sample) ||
      is_null(ids) ||
      anyNA(codes) ||
      !all(codes %in% 1:4) ||
      !identical(k, as.integer(max(get_stages_executed(sample)))) ||
      is_null(column) ||
      is_null(size) ||
      is_null(record$column_type) ||
      length(sizes) != length(codes) ||
      anyNA(sizes[held]) ||
      any(sizes[held] < 0)
  ) {
    abort_samplyr(
      c(
        "The recorded dispositions do not match the replayed sample.",
        "x" = "The record has {length(codes)} code{?s} at stage {k} for a sample
               of {nrow(sample)} row{?s}, with categories 1 to 4 and a size
               for every unit not fielded."
      ),
      class = "samplyr_error_replay_settlement",
      call = call
    )
  }
  category <- rep(NA_integer_, nrow(sample))
  category[order(ids)] <- codes
  # The response status column is not in the frame, so it is rebuilt.
  kept <- column %in%
    names(sample) &&
    identical(reserve_outcome_category(sample[[column]])$category, category)
  if (!kept) {
    sample[[column]] <- reserve_status_column(category, record$column_type)
  }
  # The recorded sizes replace those of the frame, which may differ.
  by_row <- rep(NA_real_, nrow(sample))
  by_row[order(ids)] <- sizes
  if (!size %in% names(sample) || !is.numeric(sample[[size]])) {
    sample[[size]] <- NA_real_
  }
  rows <- which(!is.na(by_row))
  sample[[size]][rows] <- by_row[rows]
  record_disposition_codes(
    sample,
    k,
    list(category = category, bad = rep(FALSE, nrow(sample))),
    column = column,
    column_type = record$column_type,
    unit_size = size,
    call = call
  )
}

#' The recorded sizes of a design file, `NULL` read as missing
#'
#' `NULL` when the record has no sizes, which `replay_design()` rejects.
#' @noRd
replay_disposition_sizes <- function(sizes) {
  if (is_null(sizes)) {
    return(NULL)
  }
  out <- vapply(
    sizes,
    function(v) if (is_null(v)) NA_real_ else as.double(v),
    double(1)
  )
  unname(out)
}

#' Stop with an error for a sample with units not fielded, in the functions
#' that do not yet support them
#'
#' When all units of a record were fielded, the sample is unchanged from the
#' draw, so the check passes, as the export does.
#' @noRd
check_no_dispositions <- function(x, fn_name, action, call = caller_env()) {
  check_dispositions_kept(x, fn_name, call = call)
  if (!holds_unfielded_units(x)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot {action} a sample with units recorded as not
       fielded.",
      "i" = "Export it with {.fn as_svydesign} or {.fn as_svrepdesign}, which
             export those units as rows."
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' The stages recorded by the calls that built a sample, whether it contains
#' them or not
#' @noRd
chain_disposition_stages <- function(x) {
  meta <- attr(x, "metadata")
  stages <- names(meta$dispositions)
  parent <- meta$continued_from
  while (is.list(parent)) {
    stages <- c(stages, names(parent$dispositions))
    parent <- parent$continued_from
  }
  unique(stages)
}

#' Stop with an error for a sample with recorded units it no longer contains
#'
#' A continuation has the record of the sample it continues. A continuation
#' saved without that record names it in `continued_from` only.
#' @noRd
check_dispositions_kept <- function(x, fn_name, call = caller_env()) {
  lost <- setdiff(chain_disposition_stages(x), names(sample_dispositions(x)))
  if (length(lost) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} cannot use a sample that lost the units recorded as
       not fielded at stage {lost}.",
      "x" = "They were recorded by an earlier call, and this sample does not
             contain the record.",
      "i" = "Continue the recorded sample again with {.fn execute}."
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' The next steps allowed for a sample with recorded units
#'
#' Its replicates have the record. Panels would lose it at the occasion, and
#' with no fielded unit there is no unit to draw in.
#' @noRd
check_recorded_next <- function(sample, panels, call = caller_env()) {
  check_dispositions_kept(sample, "execute", call = call)
  recorded <- length(sample_dispositions(sample)) > 0L
  if (!recorded) {
    return(invisible(NULL))
  }
  if (
    !is_null(panels) ||
      !is_null(sample_panel_record(sample)) ||
      !is_null(sample_occasion(sample))
  ) {
    abort_samplyr(
      c(
        "{.arg panels} cannot be drawn in a sample with units recorded as
         not fielded.",
        "i" = "A unit not fielded at one occasion of a rotation is not
               supported yet."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (nrow(sample) == 0L) {
    abort_samplyr(
      c(
        "No unit of this sample was fielded, so no stage can be drawn in
         it.",
        "i" = "Every unit of the last recorded stage is coded as not
               fielded, unknown or ineligible."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  invisible(NULL)
}
