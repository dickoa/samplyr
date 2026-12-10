## Recording the units a stage could not field

#' Units a stage could not field
#'
#' An enumeration area that local authorities refuse, that insecurity
#' closes or that the team cannot reach has no listing, so no households
#' can be drawn in it. Dropping it from the sample loses its weight, and
#' `on_empty` would count it as verified empty, which biases totals down.
#' samplyr keeps such a unit in the sample with its code and its weight, so
#' that the analysis can adjust for it. The adjustment itself belongs to
#' the estimation layer, as for households that do not respond.
#'
#' # Workflow
#'
#' Execute the stages down to the one whose units were fielded, join the
#' field's code for each unit, and record the codes:
#'
#' ```r
#' eas <- execute(design, bfa_eas, stages = 1, seed = 1)
#' eas <- dplyr::left_join(eas, ea_report, by = "ea_id")
#' recorded <- execute(eas, response_status = ea_result,
#'                     unit_size = households)
#' sample <- execute(recorded, listing, seed = 2)
#' ```
#'
#' The recorded sample keeps the units coded 1 with their weights
#' unchanged, and holds the others for the export. The next stage is drawn
#' in the units coded 1, so the listing needs no rows for the others. A
#' unit missing from the listing without a code is still refused
#' (`samplyr_error_frame_missing_parent`). [summary()] prints the share of
#' eligible units that were fielded, pooled over the stage, under the name
#' of the svyplan argument for that stage, such as `resp_rate_1`, so the
#' next round can plan its take. It lists the pools left with fewer than
#' two fielded units, and the object it returns keeps the share of each
#' pool.
#'
#' `unit_size` names the column that counts the final units of each unit,
#' such as the households of an EA. It weights the units not fielded in the
#' export and is read on those units only. Name it explicitly even when the
#' stage is drawn with probabilities proportional to a size, since a
#' measure of size is not always a count of final units.
#'
#' # Codes
#'
#' The codes are those of [reserve_lists]: AAPOR final dispositions read by
#' their leading digit, or the words `"interview"`, `"noninterview"`,
#' `"unknown"` and `"ineligible"`. Every unit of the stage needs one, and
#' the rows of a unit carry the same code.
#'
#' | Code | Use for a unit of a stage |
#' |---|---|
#' | 1 | fielded |
#' | 2 | eligible, not fielded, such as a refusal or an area closed by insecurity |
#' | 3 | not reached, and whether it is in scope is unknown |
#' | 4 | verified to hold no final units, such as an area with no dwellings left |
#'
#' An area exists by construction, so an EA that was not reached is coded
#' 2, as the DHS program counts every selected cluster not interviewed in
#' its cluster response rate (ICF 2012). Code 3 suits units whose status
#' can stay unknown, such as a school never confirmed to be open, for which
#' Valliant, Dever and Kreuter (2018, section 13.4) apply an
#' unknown-eligibility adjustment before the nonresponse adjustment.
#'
#' # Export
#'
#' Once the last stage is drawn, [as_svydesign()] and [as_svrepdesign()]
#' export the sample by ultimate clusters, as a settled reserve is exported.
#' Before, they refuse it. A sample where every unit was fielded exports as
#' the same sample never recorded. Each unit coded 2, 3 or 4
#' becomes one row with its frame columns and its code, and a weight equal
#' to its weight through its stage times its `unit_size`. The columns of
#' later stages and of joined outcomes hold `NA`. A unit of the first stage
#' is a primary unit of its own in its stratum. A unit of a later stage sits
#' in its primary unit. A unit taken with certainty has no first-stage
#' variance. It is a census stratum of its own, with a finite population
#' correction of one unit out of one in [as_svydesign()], and it keeps its
#' full weight in every replicate.
#'
#' Until an adjustment moves it, the weight of those rows is left out of
#' estimates, which therefore need `na.rm = TRUE`. The export warns of each
#' pool where no unit was fielded and names it
#' (`samplyr_warning_disposition_no_fielded`). With replicate weights,
#' [svrep::redistribute_weights()] moves it to the fielded units of a class
#' in every replicate. Each class needs fielded units with a positive
#' weight to take it, in the full sample and in every replicate. A
#' bootstrap replicate can leave out every fielded unit of a class, even
#' with two or more, and the weight of that class is then lost in that
#' replicate. The check below stops on such a class before the adjustment.
#' It builds one class identifier from the keys and passes it to the
#' adjustment, so both read the same classes, and it stops first on a unit
#' with a missing key, which would belong to no class:
#'
#' ```r
#' rep <- as_svrepdesign(sample, type = "bootstrap", replicates = 500)
#' v <- rep$variables
#' keys <- v[c("region", "urban_rural")]
#' if (anyNA(keys)) {
#'   stop("A unit has a missing weighting class key")
#' }
#' rep$variables$class <- vctrs::vec_group_id(keys)
#' w <- cbind(weights(rep, type = "sampling"), weights(rep, type = "analysis"))
#' give <- rowsum(
#'   w * (v$ea_result %in% c("noninterview", "unknown")),
#'   rep$variables$class
#' )
#' take <- rowsum(w * (v$ea_result %in% "interview"), rep$variables$class)
#' short <- rownames(give)[rowSums(give > 0 & take == 0) > 0]
#' if (length(short) > 0L) {
#'   print(unique(keys[rep$variables$class %in% short, ]))
#'   stop("No fielded weight to take the weight of the classes above")
#' }
#' rep <- svrep::redistribute_weights(
#'   rep,
#'   reduce_if = ea_result %in% c("noninterview", "unknown"),
#'   increase_if = ea_result %in% "interview",
#'   by = "class"
#' )
#' ```
#'
#' A class it stops on is widened, for example by merging it with a
#' neighboring class, which is a choice of the analysis.
#'
#' A unit coded 4 is neither reduced nor increased, so it keeps its weight
#' and estimates the units with no final units. With the stage drawn with
#' probabilities proportional to `unit_size`, and listings that find the
#' sizes of the frame, the factor is the number of eligible units over the
#' number fielded in the class, the cluster response rate of the DHS (ICF
#' 2012, section 1.13.4). The adjustment of Valliant, Dever and Kreuter
#' (2018, section 13.7) applies to the units' own base weights, which
#' differ under such a draw, and can be computed from `.weight_k`. The
#' household adjustment follows, on the households' own codes.
#'
#' # Several stages
#'
#' Each stage above the last can be recorded once, before the next stage is
#' drawn: execute it, record it, then continue. The codes of each stage
#' stay in their own column, and the adjustment runs one level at a time
#' from the top, so that a unit's factor multiplies the factor of the units
#' above it. A unit drawn more than once with replacement is coded per
#' draw. The last stage is not recorded, since its rows stay in the sample
#' with their codes, as `vignette("survey-analysis")` describes.
#'
#' Replicates that follow every stage, `"rwyb"`, `"mrbbootstrap"` and the
#' generalized types, are refused, since a unit not fielded has no rows at
#' the stages below it (`samplyr_error_disposition_export`). So are an
#' occasion, [share_weights()], [stack_frames()] and [varcomp()], while a
#' unit is not fielded. When every unit was fielded, those three run as on
#' the sample never recorded.
#' [variance_estimators()] reports the types this export supports.
#' [execute()] does not record a sample drawn in panels, and draws no
#' panels in a recorded sample (`samplyr_error_disposition_stage`).
#' Replicates drawn with `reps` below the recorded stage carry the record,
#' and a replicate taken with `dplyr::filter(sample, .replicate == r)`
#' exports with it. A new phase can be drawn from a recorded sample, such
#' as a subsample of its households, but its exports are refused
#' (`samplyr_error_disposition_export`), as [variance_estimators()] reports
#' before the draw. When every unit was fielded, the new phase exports as
#' it would without the record. [write_design()] records the codes and the
#' sizes of the units not fielded, and [replay_design()] rebuilds the
#' recorded sample from them, so a size joined or corrected after the draw
#' comes back on those units, the only ones whose size the export reads. A
#' fielded unit holds the frame's value, `NA` for a column joined after the
#' draw, so join it again to analyze it.
#'
#' A stage that lists a reserve is settled from its codes instead
#' ([reserve_lists]), and the two can be combined in one sample: units
#' recorded at one stage, a reserve settled at a later one.
#'
#' @references
#' ICF (2012). *Demographic and Health Survey Sampling and Household
#' Listing Manual*. MEASURE DHS, ICF International.
#'
#' Valliant, R., Dever, J. A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*, 2nd ed. Springer.
#'
#' @seealso [execute()] for `response_status` and `unit_size`,
#'   [reserve_lists] for a stage that substitutes, [as_svrepdesign()] for
#'   export.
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
#' # The field report: one EA refused, one closed by insecurity
#' eas$ea_result <- "interview"
#' eas$ea_result[c(3, 17)] <- "noninterview"
#' recorded <- execute(eas, response_status = ea_result,
#'                     unit_size = households)
#' summary(recorded)
#'
#' # The listing covers the fielded EAs only
#' fielded <- as.data.frame(recorded)
#' listing <- data.frame(ea_id = rep(fielded$ea_id, fielded$households))
#' set.seed(1)
#' listing$members <- 1 + rpois(nrow(listing), 4)
#' households <- execute(recorded, listing, seed = 2027)
#'
#' # Fielded EAs in each class of the adjustment, at least two each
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
#' a sample whose last executed stage draws no reserve. It keeps the units
#' coded 1, holds the others in the metadata for the export, and leaves every
#' weight unchanged.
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
        "{.arg response_status} cannot record the units of a sample drawn
         in panels.",
        "i" = "A unit that is not fielded at one occasion of a rotation is
               not yet handled."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (is_tbl_sample(sample_prev_phase(sample)$sample)) {
    abort_samplyr(
      c(
        "{.arg response_status} cannot record the units of a second
         phase.",
        "i" = "Units not fielded are recorded in a sample of one phase, and
               no new phase is drawn from it."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (k >= length(design$stages)) {
    abort_samplyr(
      c(
        "{.arg response_status} records the units of a stage that a later
         stage is drawn in.",
        "x" = "Stage {k} is the design's last stage.",
        "i" = "Keep its rows with their codes and adjust for nonresponse in
               the analysis, as {.code vignette(\"survey-analysis\")}
               shows."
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
               sample it was drawn in."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  if (is_null(unit_size)) {
    abort_samplyr(
      c(
        "{.arg response_status} on stage {k}, which draws no reserve, needs
         {.arg unit_size}.",
        "i" = "{.arg unit_size} names the column that counts the final units
               of each unit of the stage, such as the households of an EA.
               It weights the units that were not fielded in the export."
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
#' draws apart, or a row when the stage is not clustered. Its pool is the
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
      # The columns alone, one row per unit, without the sample's metadata.
      rows = tibble::as_tibble(lapply(data, vctrs::vec_slice, held)),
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

#' Refuse codes or sizes a record cannot use, naming the units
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
    missing = "Some units have no code, but every unit of the stage needs
               one.",
    mixed = "The rows of one unit carry different codes.",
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
        "The recorded dispositions do not fit the replayed sample.",
        "x" = "They record {length(codes)} code{?s} at stage {k} for a sample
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
#' `NULL` when the record holds no sizes, which replay refuses.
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

#' Refuse a sample with units not fielded where they are not yet handled
#'
#' A record whose units were all fielded leaves the sample as drawn, so it
#' passes, as its export does.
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
             keep those units as rows."
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' The stages the calls behind a sample recorded, whether it holds them or not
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

#' Refuse a sample whose earlier calls recorded units it no longer holds
#'
#' A continuation carries the record of the sample it continues. One saved
#' before a route carried it names the record in `continued_from` only.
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
      "x" = "An earlier call recorded them, and this sample does not hold
             the record.",
      "i" = "Continue the recorded sample again with {.fn execute}."
    ),
    class = "samplyr_error_disposition_export",
    call = call
  )
}

#' What a sample with recorded units can do next
#'
#' Its replicates carry the record. Panels would lose it at the occasion,
#' and a record with no fielded unit leaves no unit to draw in.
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
        "i" = "A unit that is not fielded at one occasion of a rotation is
               not yet handled."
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
        "i" = "Every unit of its last recorded stage is coded as not
               fielded, unknown or ineligible."
      ),
      class = "samplyr_error_disposition_stage",
      call = call
    )
  }
  invisible(NULL)
}
