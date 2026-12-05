#' Frame digest internals
#'
#' The frame digest is a compact, versioned execution manifest
#' attached to executed samples under `metadata$frame_digest`: frames,
#' selection pools, resolved chances, allocation, and the
#' selected-unit trace. It is a plain list of base-typed records and
#' data frames whose size scales with selection pools, retained
#' cluster units, and quantile bins rather than with frame rows.
#' Cluster stages keep one unit row per cluster for downstream
#' linkage, so a stage whose clusters are single frame rows grows
#' with the frame. `execute(frame_digest = "none")` opts out.
#'
#' @name digest
#' @family extension APIs
#' @examples
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 20) |>
#'   execute(bfa_eas, seed = 1)
#'
#' # frame_summary() is the stable tabular view of the same manifest
#' frame_summary(sample, detail = "stage")
#'
#' # get_frame_digest() returns the raw list for extension packages
#' str(get_frame_digest(sample), max.level = 1)
NULL

#' Current frame digest schema version
#' @noRd
frame_digest_version <- 2L

#' The schema versions this build reads
#'
#' Version 3 adds a pool column `cohort`, for the stages of a master whose
#' primary units hold several cohorts, and with it `n_excluded`, the units
#' each pool's exclusion left out. A digest without them stays at 2, so
#' earlier builds still read it, and one with them is refused by them rather
#' than read as cohorts drawn at once.
#'
#' Version 4 adds a pool column `n_reserve`, the reserve units each pool of a
#' reserve stage lists after its take. A build that predates it refuses the
#' digest rather than read the list as the take.
#' @noRd
frame_digest_versions <- c(2L, 3L, 4L)

#' The version a digest's stage records call for
#' @noRd
digest_schema_version <- function(stages) {
  has_pool_col <- function(col) {
    any(vapply(stages, function(s) col %in% names(s$pools), logical(1)))
  }
  if (has_pool_col("n_reserve")) {
    4L
  } else if (has_pool_col("cohort")) {
    3L
  } else {
    frame_digest_version
  }
}

#' @noRd
digest_status_values <- c("complete", "partial", "invalidated")

#' @noRd
digest_privacy_modes <- c("summary", "full")

#' @noRd
digest_scope_values <- c(
  "eligible",
  "universe",
  "conditional",
  "partial",
  "unknown"
)

#' @noRd
digest_chance_kind_values <- c("inclusion_probability", "expected_hits")

#' Per-stage probabilities tier: do the recorded chances equal the
#' design's true first-order chances, or a target the method honors to
#' a documented approximation (SPS, Pareto, registered "approximate")?
#' @noRd
digest_probabilities_values <- c("exact", "approximate")

#' @noRd
digest_order_kind_values <- c("input", "control", "method", "conventional")

#' @noRd
digest_storage_values <- c("constant", "units", "quantiles")

#' @noRd
digest_chance_status_values <- c(
  "executed",
  "design_resolved",
  "summarized",
  "unavailable"
)

#' Required columns of the per-stage tables
#' @noRd
digest_pool_cols <- c(
  "pool_id",
  "parent_unit",
  "N",
  "n_target",
  "n_expected",
  "n_realized",
  "scope",
  "chance_status"
)

#' @noRd
digest_unit_cols <- c(
  "unit_id",
  "pool_id",
  "unit_order",
  "chance",
  "is_certainty"
)

#' @noRd
digest_distribution_cols <- c("pool_id", "quantile", "chance")

#' @noRd
digest_selected_cols <- c("pool_id", "unit_id", "occurrence")

#' Pool-table column names that stratum columns must not collide with
#' @noRd
digest_reserved_pool_cols <- c(
  digest_pool_cols,
  "chance",
  "n_descendants",
  "parent_occurrence",
  "stage",
  "take_rate",
  "cohort",
  "n_excluded",
  "n_reserve",
  "unit_level",
  "chance_kind",
  "probabilities",
  "storage",
  "n_pools"
)

#' Build one frame registry record
#'
#' The digest constructors are light-weight builders for the execution
#' hot path. They shape and coerce, while the full invariant matrix lives in
#' validate_frame_digest(), which runs once on the assembled digest.
#'
#' @param frame_id Integer identifier, unique within the digest.
#' @param fingerprint_exact Exact-replay content hash of the frame
#'   (frame_content_hash), or NULL when not retained.
#' @param fingerprint_roles Role-scoped content hash covering only the
#'   design-relevant columns, or NULL.
#' @param n_rows Number of rows the frame had at execution.
#' @param roles Data frame with columns `column` and `role` naming the
#'   design-relevant columns, or NULL.
#' @param scope Population scope of the frame as supplied.
#' @noRd
new_digest_frame <- function(
  frame_id,
  fingerprint_exact = NULL,
  fingerprint_roles = NULL,
  n_rows,
  roles = NULL,
  scope = "universe"
) {
  list(
    frame_id = as.integer(frame_id),
    fingerprint_exact = fingerprint_exact,
    fingerprint_roles = fingerprint_roles,
    n_rows = as.integer(n_rows),
    roles = roles,
    scope = scope
  )
}

#' Build one stage manifest record
#'
#' `storage` determines whether probabilities are constant, unit-level, or
#' quantile summaries. `selected` holds the optional selected-unit trace.
#' @noRd
new_digest_stage <- function(
  stage_id,
  frame_ref,
  unit_level,
  scope,
  chance_kind,
  order_kind,
  storage,
  pools,
  units = NULL,
  chance_distribution = NULL,
  selected = NULL,
  strata = NULL,
  diagnostics = NULL,
  probabilities = NULL
) {
  list(
    stage_id = as.integer(stage_id),
    frame_ref = as.integer(frame_ref),
    unit_level = unit_level,
    scope = scope,
    chance_kind = chance_kind,
    probabilities = probabilities,
    order_kind = order_kind,
    storage = storage,
    strata = strata,
    pools = pools,
    units = units,
    chance_distribution = chance_distribution,
    selected = selected,
    diagnostics = diagnostics
  )
}

#' Privacy record of a digest
#' @noRd
digest_privacy <- function(
  mode = "summary",
  stable_keys = FALSE,
  labels_retained = FALSE
) {
  list(
    mode = mode,
    stable_keys = stable_keys,
    labels_retained = labels_retained
  )
}

#' Assemble a frame digest
#'
#' @param frames List of records built by new_digest_frame().
#' @param stages List of records built by new_digest_stage(), in
#'   execution order.
#' @param privacy Record built by digest_privacy().
#' @param status "complete", "partial", or "invalidated".
#' @noRd
new_frame_digest <- function(
  frames,
  stages,
  privacy = digest_privacy(),
  status = "complete"
) {
  list(
    version = digest_schema_version(stages),
    status = status,
    privacy = privacy,
    frames = frames,
    stages = stages
  )
}

#' Abort with a digest validation error
#'
#' Deep call chain below validate_frame_digest(), so call = NULL.
#' @noRd
abort_digest <- function(message, what, envir = parent.frame()) {
  abort_samplyr(
    message,
    class = c(
      paste0("samplyr_error_digest_", what),
      "samplyr_error_digest_invalid"
    ),
    call = NULL,
    envir = envir
  )
}

#' @noRd
is_scalar_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

#' @noRd
is_scalar_flag <- function(x) {
  is.logical(x) && length(x) == 1L && !is.na(x)
}

#' @noRd
is_scalar_count <- function(x) {
  is.numeric(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    is.finite(x) &&
    x >= 0 &&
    abs(x - round(x)) < sqrt(.Machine$double.eps)
}

#' Require the exact frame digest schema supported by this release
#' @noRd
check_frame_digest_version <- function(version) {
  if (!is_scalar_count(version)) {
    abort_digest(
      "The frame digest has no valid {.field version} field.",
      "malformed"
    )
  }
  if (version %in% frame_digest_versions) {
    return(invisible(NULL))
  }
  if (version < min(frame_digest_versions)) {
    abort_digest(
      c(
        "Frame digest schema version {version} is unsupported by this
         version of samplyr.",
        "i" = "Use the samplyr version that wrote this artifact to
               read it.",
        "i" = "To use the current samplyr, re-execute the original
               design and save it again."
      ),
      "version"
    )
  }
  abort_digest(
    c(
      "Frame digest schema version {version} is newer than the
       supported version{?s} {frame_digest_versions}.",
      "i" = "Update samplyr to a newer version to read this artifact."
    ),
    "version"
  )
}

#' Finite integerish vector with no NA
#' @noRd
is_id_vector <- function(x) {
  is.numeric(x) &&
    all(is.finite(x)) &&
    all(abs(x - round(x)) < sqrt(.Machine$double.eps))
}

#' Validate every invariant of a frame digest
#'
#' Checks the digest against the schema contract: identifier
#' uniqueness, parent links, chance ranges by chance_kind, storage and
#' scope declarations, n_expected consistency with the retained chance
#' representation, selected-trace linkage, and certainty declarations.
#'
#' @param x A frame digest list.
#' @param tol Absolute-relative tolerance for exact representations
#'   (constant and units storage) and for certainty declarations.
#' @param quantile_tol Looser relative tolerance for n_expected checks
#'   against compressed quantile representations.
#' @return `x`, invisibly.
#' @noRd
validate_frame_digest <- function(x, tol = 1e-6, quantile_tol = 0.05) {
  if (!is.list(x)) {
    abort_digest("A frame digest must be a list.", "malformed")
  }
  check_frame_digest_version(x$version)
  if (!is_scalar_string(x$status) || !x$status %in% digest_status_values) {
    abort_digest(
      "{.field status} must be one of {.val {digest_status_values}}.",
      "field"
    )
  }
  validate_digest_privacy(x$privacy)
  frame_ids <- validate_digest_frames(x$frames)

  stages <- x$stages
  if (!is.list(stages) || length(stages) == 0) {
    abort_digest(
      "A frame digest needs at least one stage record.",
      "malformed"
    )
  }
  if (!identical(as.integer(x$version), digest_schema_version(stages))) {
    abort_digest(
      "A frame digest is version 4 exactly when its pools carry
       {.field n_reserve}, and otherwise version 3 exactly when they carry
       {.field cohort}.",
      "version"
    )
  }
  stage_ids <- vapply(
    stages,
    function(s) {
      id <- s$stage_id
      if (!is_scalar_count(id)) {
        abort_digest(
          "Every stage record needs an integer {.field stage_id}.",
          "field"
        )
      }
      as.integer(id)
    },
    integer(1)
  )
  if (anyDuplicated(stage_ids)) {
    abort_digest("Stage ids must be unique.", "duplicate_id")
  }

  prev <- NULL
  for (pos in seq_along(stages)) {
    validate_digest_stage(
      stages[[pos]],
      pos,
      frame_ids,
      prev,
      tol = tol,
      quantile_tol = quantile_tol
    )
    prev <- stages[[pos]]
  }

  # Partial digests may retain frames outside the common replicated prefix.
  referenced <- vapply(stages, function(s) as.integer(s$frame_ref), integer(1))
  orphaned <- setdiff(frame_ids, referenced)
  if (length(orphaned) > 0 && identical(x$status, "complete")) {
    abort_digest(
      c(
        "Every recorded frame must be the frame of some stage.",
        "x" = "Recorded but claimed by no stage: {.val {orphaned}}.",
        "i" = "Stage frame references: {.val {referenced}}."
      ),
      "frame_ref"
    )
  }

  invisible(x)
}

#' @noRd
validate_digest_privacy <- function(privacy) {
  if (
    !is.list(privacy) ||
      !is_scalar_string(privacy$mode) ||
      !privacy$mode %in% digest_privacy_modes ||
      !is_scalar_flag(privacy$stable_keys) ||
      !is_scalar_flag(privacy$labels_retained)
  ) {
    abort_digest(
      c(
        "{.field privacy} must be a list with {.field mode} in
         {.val {digest_privacy_modes}} and logical scalars
         {.field stable_keys} and {.field labels_retained}.",
        "i" = "Use {.fn digest_privacy} to build it."
      ),
      "field"
    )
  }
  invisible(privacy)
}

#' @return Integer vector of validated frame ids.
#' @noRd
validate_digest_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0) {
    abort_digest(
      "A frame digest needs at least one frame record.",
      "malformed"
    )
  }
  ids <- vapply(
    frames,
    function(f) {
      if (!is.list(f) || !is_scalar_count(f$frame_id)) {
        abort_digest(
          "Every frame record needs an integer {.field frame_id}.",
          "field"
        )
      }
      if (!is_scalar_count(f$n_rows)) {
        abort_digest(
          "Frame record {f$frame_id} needs an integer {.field n_rows}.",
          "field"
        )
      }
      if (!is_scalar_string(f$scope) || !f$scope %in% digest_scope_values) {
        abort_digest(
          "Frame record {f$frame_id}: {.field scope} must be one of
           {.val {digest_scope_values}}.",
          "field"
        )
      }
      for (fp in c("fingerprint_exact", "fingerprint_roles")) {
        if (!is_null(f[[fp]]) && !is_scalar_string(f[[fp]])) {
          abort_digest(
            "Frame record {f$frame_id}: {.field {fp}} must be a string
             or NULL.",
            "field"
          )
        }
      }
      if (
        !is_null(f$roles) &&
          !(is.data.frame(f$roles) &&
            all(c("column", "role") %in% names(f$roles)))
      ) {
        abort_digest(
          "Frame record {f$frame_id}: {.field roles} must be NULL or a
           data frame with columns {.field column} and {.field role}.",
          "field"
        )
      }
      as.integer(f$frame_id)
    },
    integer(1)
  )
  if (anyDuplicated(ids)) {
    abort_digest("Frame ids must be unique.", "duplicate_id")
  }
  ids
}

#' @noRd
validate_digest_stage <- function(
  stage,
  pos,
  frame_ids,
  prev,
  tol,
  quantile_tol
) {
  id <- stage$stage_id

  if (!is_scalar_count(stage$frame_ref) || !stage$frame_ref %in% frame_ids) {
    abort_digest(
      "Stage {id}: {.field frame_ref} does not match any recorded
       frame.",
      "broken_link"
    )
  }
  if (!is_scalar_string(stage$unit_level) || !nzchar(stage$unit_level)) {
    abort_digest(
      "Stage {id}: {.field unit_level} must be a non-empty string.",
      "field"
    )
  }
  enums <- list(
    scope = digest_scope_values,
    chance_kind = digest_chance_kind_values,
    order_kind = digest_order_kind_values,
    storage = digest_storage_values
  )
  for (field in names(enums)) {
    value <- stage[[field]]
    allowed <- enums[[field]]
    if (!is_scalar_string(value) || !value %in% allowed) {
      abort_digest(
        "Stage {id}: {.field {field}} must be one of {.val {allowed}}.",
        "field"
      )
    }
  }
  # Older digests carry no probability tier.
  if (
    !is_null(stage$probabilities) &&
      (!is_scalar_string(stage$probabilities) ||
        !stage$probabilities %in% digest_probabilities_values)
  ) {
    abort_digest(
      "Stage {id}: {.field probabilities} must be NULL or one of
       {.val {digest_probabilities_values}}.",
      "field"
    )
  }

  pools <- validate_digest_pools(stage, pos, prev, tol)
  units <- validate_digest_units(stage, pools, tol)
  validate_digest_distribution(stage, pools, tol)
  validate_digest_n_expected(stage, pools, units, tol, quantile_tol)
  validate_digest_selected(stage, pools, units)

  if (!is_null(stage$diagnostics) && !is.list(stage$diagnostics)) {
    abort_digest(
      "Stage {id}: {.field diagnostics} must be NULL or a list.",
      "field"
    )
  }
  invisible(stage)
}

#' @return The validated pools data frame.
#' @noRd
validate_digest_pools <- function(stage, pos, prev, tol) {
  id <- stage$stage_id
  pools <- stage$pools
  if (!is.data.frame(pools)) {
    abort_digest(
      "Stage {id}: {.field pools} must be a data frame.",
      "malformed"
    )
  }
  missing_cols <- setdiff(digest_pool_cols, names(pools))
  if (length(missing_cols) > 0) {
    abort_digest(
      "Stage {id}: {.field pools} is missing column{?s}
       {.field {missing_cols}}.",
      "malformed"
    )
  }
  if (!is_id_vector(pools$pool_id)) {
    abort_digest(
      "Stage {id}: {.field pool_id} must be integers without NA.",
      "field"
    )
  }
  if (anyDuplicated(pools$pool_id)) {
    abort_digest(
      "Stage {id}: pool ids must be unique within the stage.",
      "duplicate_id"
    )
  }

  strata <- stage$strata
  if (!is_null(strata)) {
    if (!is.character(strata) || anyNA(strata)) {
      abort_digest(
        "Stage {id}: {.field strata} must be a character vector of
         pool column names.",
        "field"
      )
    }
    missing_strata <- setdiff(strata, names(pools))
    if (length(missing_strata) > 0) {
      abort_digest(
        "Stage {id}: stratum column{?s} {.field {missing_strata}} not
         found in {.field pools}.",
        "broken_link"
      )
    }
    reserved <- intersect(strata, digest_reserved_pool_cols)
    if (length(reserved) > 0) {
      abort_digest(
        "Stage {id}: stratum column{?s} {.field {reserved}} collide
         with reserved digest column names.",
        "field"
      )
    }
  }

  for (col in c("scope", "chance_status")) {
    allowed <- if (col == "scope") {
      digest_scope_values
    } else {
      digest_chance_status_values
    }
    values <- pools[[col]]
    if (!is.character(values) || anyNA(values) || !all(values %in% allowed)) {
      abort_digest(
        "Stage {id}: pool {.field {col}} values must be one of
         {.val {allowed}}.",
        "field"
      )
    }
  }

  check_nonneg <- function(col, integerish = FALSE) {
    values <- pools[[col]]
    if (!is.numeric(values)) {
      abort_digest(
        "Stage {id}: pool column {.field {col}} must be numeric.",
        "field"
      )
    }
    present <- values[!is.na(values)]
    bad <- any(!is.finite(present)) ||
      any(present < 0) ||
      (integerish && !is_id_vector(present))
    if (length(present) > 0 && bad) {
      abort_digest(
        "Stage {id}: pool column {.field {col}} must contain
         non-negative {if (integerish) 'integers' else 'numbers'}.",
        "field"
      )
    }
  }
  check_nonneg("N", integerish = TRUE)
  check_nonneg("n_target")
  check_nonneg("n_expected")
  check_nonneg("n_realized", integerish = TRUE)

  if ("chance" %in% names(pools)) {
    check_chance_range(
      pools$chance[!is.na(pools$chance)],
      stage$chance_kind,
      "Stage {id}: pool {.field chance}",
      tol
    )
    if (stage$storage != "constant" && !all(is.na(pools$chance))) {
      abort_digest(
        "Stage {id}: pool {.field chance} may only carry values under
         {.val constant} storage; unit chances belong in the units or
         distribution table.",
        "storage"
      )
    }
  }
  if (stage$storage == "constant") {
    resolvable <- pools$chance_status != "unavailable"
    chance <- if ("chance" %in% names(pools)) pools$chance else NULL
    if (is_null(chance) || anyNA(chance[resolvable])) {
      abort_digest(
        "Stage {id}: {.val constant} storage requires a non-missing
         pool {.field chance} for every pool whose chance is not
         {.val unavailable}.",
        "storage"
      )
    }
  }

  if (stage$chance_kind == "inclusion_probability") {
    over <- !is.na(pools$n_realized) &
      !is.na(pools$N) &
      pools$n_realized > pools$N
    if (any(over)) {
      abort_digest(
        "Stage {id}: {.field n_realized} exceeds pool size {.field N}
         for {cli::qty(sum(over))}pool{?s} {.val {pools$pool_id[over]}} in a
         without-replacement stage.",
        "allocation"
      )
    }
  }

  if ("n_descendants" %in% names(pools)) {
    check_nonneg("n_descendants", integerish = TRUE)
  }
  if ("n_reserve" %in% names(pools)) {
    check_nonneg("n_reserve", integerish = TRUE)
  }
  if ("cohort" %in% names(pools)) {
    cohort <- pools$cohort
    if (!is_id_vector(cohort) || any(cohort < 1)) {
      abort_digest(
        "Stage {id}: {.field cohort} must be positive integers.",
        "field"
      )
    }
  }
  if ("n_excluded" %in% names(pools)) {
    if (!"cohort" %in% names(pools)) {
      abort_digest(
        "Stage {id}: {.field n_excluded} is recorded only with
         {.field cohort}.",
        "field"
      )
    }
    check_nonneg("n_excluded", integerish = TRUE)
  }
  if ("parent_occurrence" %in% names(pools)) {
    occ <- pools$parent_occurrence
    if (!is_id_vector(occ) || any(occ < 1)) {
      abort_digest(
        "Stage {id}: {.field parent_occurrence} must be positive
         integers.",
        "field"
      )
    }
  }

  parent <- pools$parent_unit
  if (!is.numeric(parent) && !all(is.na(parent))) {
    abort_digest(
      "Stage {id}: {.field parent_unit} must be integer or NA.",
      "field"
    )
  }
  if (pos == 1L) {
    if (!all(is.na(parent))) {
      abort_digest(
        "Stage {id}: first-stage pools must not declare a
         {.field parent_unit}.",
        "broken_link"
      )
    }
  } else if (
    identical(prev$storage, "units") &&
      identical(prev$unit_level, "cluster")
  ) {
    if (anyNA(parent) || !is_id_vector(parent)) {
      abort_digest(
        "Stage {id}: later-stage pools must reference a
         {.field parent_unit} in the previous stage.",
        "broken_link"
      )
    }
    if (!all(parent %in% prev$units$unit_id)) {
      abort_digest(
        "Stage {id}: {.field parent_unit} references units that do not
         exist in stage {prev$stage_id}.",
        "broken_link"
      )
    }
  } else if (!all(is.na(parent))) {
    # Element stages have no parent cluster registry.
    abort_digest(
      "Stage {id}: pools cannot reference a {.field parent_unit}
       because stage {prev$stage_id} retained no cluster registry.",
      "broken_link"
    )
  }
  pools
}

#' Range check for a chance vector under a chance kind
#' @noRd
check_chance_range <- function(
  values,
  chance_kind,
  where,
  tol,
  envir = parent.frame()
) {
  if (length(values) == 0) {
    return(invisible(NULL))
  }
  if (!is.numeric(values) || any(!is.finite(values))) {
    abort_digest(
      paste0(where, " values must be finite numbers."),
      "chance",
      envir = envir
    )
  }
  if (chance_kind == "inclusion_probability") {
    if (any(values < -tol) || any(values > 1 + tol)) {
      abort_digest(
        paste0(
          where,
          " values must lie in [0, 1] for inclusion probabilities."
        ),
        "chance",
        envir = envir
      )
    }
  } else if (any(values < -tol)) {
    abort_digest(
      paste0(where, " values must be non-negative for expected hits."),
      "chance",
      envir = envir
    )
  }
  invisible(NULL)
}

#' @return The validated units data frame, or NULL.
#' @noRd
validate_digest_units <- function(stage, pools, tol) {
  id <- stage$stage_id
  units <- stage$units
  if (stage$storage == "units" && is_null(units)) {
    abort_digest(
      "Stage {id}: {.val units} storage requires a {.field units}
       table.",
      "storage"
    )
  }
  if (stage$storage != "units" && !is_null(units)) {
    abort_digest(
      "Stage {id}: a {.field units} table is only allowed under
       {.val units} storage (declared: {.val {stage$storage}}).",
      "storage"
    )
  }
  if (is_null(units)) {
    return(NULL)
  }
  # Only a stage without pools, on an empty register, has no units.
  if (!is.data.frame(units) || (nrow(units) == 0 && nrow(pools) > 0)) {
    abort_digest(
      "Stage {id}: {.field units} must be a data frame with at least
       one row.",
      "malformed"
    )
  }
  missing_cols <- setdiff(digest_unit_cols, names(units))
  if (length(missing_cols) > 0) {
    abort_digest(
      "Stage {id}: {.field units} is missing column{?s}
       {.field {missing_cols}}.",
      "malformed"
    )
  }
  if (!is_id_vector(units$unit_id)) {
    abort_digest(
      "Stage {id}: {.field unit_id} must be integers without NA.",
      "field"
    )
  }
  if (anyDuplicated(units$unit_id)) {
    abort_digest(
      "Stage {id}: unit ids must be unique within the stage.",
      "duplicate_id"
    )
  }
  if (!all(units$pool_id %in% pools$pool_id)) {
    abort_digest(
      "Stage {id}: {.field units} references pools that are not in the
       pool registry.",
      "broken_link"
    )
  }
  if (!is_id_vector(units$unit_order)) {
    abort_digest(
      "Stage {id}: {.field unit_order} must be integers without NA.",
      "field"
    )
  }
  order_dup <- vapply(
    split(units$unit_order, units$pool_id),
    anyDuplicated,
    integer(1)
  )
  if (any(order_dup > 0)) {
    abort_digest(
      "Stage {id}: {.field unit_order} must be unique within each
       pool.",
      "field"
    )
  }

  status_by_pool <- pools$chance_status[
    match(units$pool_id, pools$pool_id)
  ]
  chance_na <- is.na(units$chance)
  if (any(chance_na & status_by_pool != "unavailable")) {
    abort_digest(
      "Stage {id}: unit {.field chance} may be NA only in pools whose
       chance is {.val unavailable}.",
      "chance"
    )
  }
  check_chance_range(
    units$chance[!chance_na],
    stage$chance_kind,
    "Stage {id}: unit {.field chance}",
    tol
  )

  if (!is.logical(units$is_certainty)) {
    abort_digest(
      "Stage {id}: {.field is_certainty} must be logical.",
      "field"
    )
  }
  if (stage$chance_kind == "inclusion_probability") {
    known <- !chance_na
    declared <- units$is_certainty[known]
    # Use the shared certainty tolerance across sample, digest, and joint data.
    implied <- is_certainty_probability(units$chance[known])
    if (anyNA(declared) || any(declared != implied)) {
      abort_digest(
        "Stage {id}: {.field is_certainty} must be TRUE exactly for
         units with inclusion probability 1.",
        "certainty"
      )
    }
  }

  if ("n_descendants" %in% names(units)) {
    desc <- units$n_descendants[!is.na(units$n_descendants)]
    if (length(desc) > 0 && (!is_id_vector(desc) || any(desc < 0))) {
      abort_digest(
        "Stage {id}: {.field n_descendants} must contain non-negative
         integers.",
        "field"
      )
    }
  }
  units
}

#' @noRd
validate_digest_distribution <- function(stage, pools, tol) {
  id <- stage$stage_id
  dist <- stage$chance_distribution
  if (stage$storage == "quantiles" && is_null(dist)) {
    abort_digest(
      "Stage {id}: {.val quantiles} storage requires a
       {.field chance_distribution} table.",
      "storage"
    )
  }
  if (stage$storage != "quantiles" && !is_null(dist)) {
    abort_digest(
      "Stage {id}: a {.field chance_distribution} table is only
       allowed under {.val quantiles} storage (declared:
       {.val {stage$storage}}).",
      "storage"
    )
  }
  if (is_null(dist)) {
    return(invisible(NULL))
  }
  if (!is.data.frame(dist) || nrow(dist) == 0) {
    abort_digest(
      "Stage {id}: {.field chance_distribution} must be a data frame
       with at least one row.",
      "malformed"
    )
  }
  missing_cols <- setdiff(digest_distribution_cols, names(dist))
  if (length(missing_cols) > 0) {
    abort_digest(
      "Stage {id}: {.field chance_distribution} is missing column{?s}
       {.field {missing_cols}}.",
      "malformed"
    )
  }
  if (!all(dist$pool_id %in% pools$pool_id)) {
    abort_digest(
      "Stage {id}: {.field chance_distribution} references pools that
       are not in the pool registry.",
      "broken_link"
    )
  }
  q <- dist$quantile
  if (!is.numeric(q) || anyNA(q) || any(q < 0) || any(q > 1)) {
    abort_digest(
      "Stage {id}: {.field quantile} values must lie in [0, 1].",
      "field"
    )
  }
  if (anyNA(dist$chance)) {
    abort_digest(
      "Stage {id}: {.field chance_distribution} chances must not be
       NA.",
      "chance"
    )
  }
  check_chance_range(
    dist$chance,
    stage$chance_kind,
    "Stage {id}: distribution {.field chance}",
    tol
  )
  if ("n_units" %in% names(dist)) {
    if (!is_id_vector(dist$n_units) || any(dist$n_units < 1)) {
      abort_digest(
        "Stage {id}: {.field n_units} must be positive integers.",
        "field"
      )
    }
    sums <- tapply(dist$n_units, dist$pool_id, sum)
    pool_N <- pools$N[match(as.numeric(names(sums)), pools$pool_id)]
    bad <- !is.na(pool_N) & as.numeric(sums) != pool_N
    if (any(bad)) {
      abort_digest(
        "Stage {id}: {.field n_units} must sum to the pool size
         {.field N} within each pool.",
        "field"
      )
    }
  }
  # Pools in the order split() visits them, the duplicate check first.
  group <- as.integer(as.factor(dist$pool_id))
  duplicated_in <- group[vctrs::vec_duplicate_detect(
    vctrs::new_data_frame(list(group = group, quantile = q))
  )]
  ord <- order(group, q)
  step_group <- group[ord][-1L]
  decreasing_in <- step_group[
    step_group == group[ord][-length(ord)] & diff(dist$chance[ord]) < -tol
  ]
  if (length(duplicated_in) > 0L || length(decreasing_in) > 0L) {
    first <- min(duplicated_in, decreasing_in)
    if (first %in% duplicated_in) {
      abort_digest(
        "Stage {id}: duplicated {.field quantile} values within a
         pool.",
        "field"
      )
    }
    abort_digest(
      "Stage {id}: {.field chance} must be non-decreasing in
       {.field quantile}; the table is a quantile function of the
       resolved chance.",
      "chance"
    )
  }
  invisible(NULL)
}

#' n_expected must match the retained chance representation
#' @noRd
validate_digest_n_expected <- function(stage, pools, units, tol, quantile_tol) {
  id <- stage$stage_id
  checkable <- !is.na(pools$n_expected) &
    pools$chance_status != "unavailable"

  represented <- switch(
    stage$storage,
    constant = ifelse(is.na(pools$chance), NA_real_, pools$N * pools$chance),
    units = {
      sums <- vapply(
        split(units$chance, units$pool_id),
        function(v) sum(v, na.rm = TRUE),
        numeric(1)
      )
      out <- sums[match(as.character(pools$pool_id), names(sums))]
      unname(out)
    },
    quantiles = {
      dist <- stage$chance_distribution
      has_n <- "n_units" %in% names(dist)
      vals <- vapply(
        split(
          if (has_n) dist$chance * dist$n_units else dist$chance,
          dist$pool_id
        ),
        if (has_n) sum else mean,
        numeric(1)
      )
      out <- unname(vals[match(as.character(pools$pool_id), names(vals))])
      if (has_n) out else out * pools$N
    }
  )
  use_tol <- if (stage$storage == "quantiles") quantile_tol else tol
  bad <- checkable &
    !is.na(represented) &
    abs(pools$n_expected - represented) > use_tol * pmax(1, pools$n_expected)
  if (any(bad)) {
    abort_digest(
      "Stage {id}: {.field n_expected} does not match the sum of
       retained chances for {cli::qty(sum(bad))}pool{?s}
       {.val {pools$pool_id[bad]}}.",
      "allocation"
    )
  }
  invisible(NULL)
}

#' @noRd
validate_digest_selected <- function(stage, pools, units) {
  id <- stage$stage_id
  selected <- stage$selected

  if (is_null(selected)) {
    realized <- pools$n_realized
    if (any(!is.na(realized) & realized > 0)) {
      abort_digest(
        "Stage {id}: pools declare selected units but the stage has no
         {.field selected} trace.",
        "trace"
      )
    }
    return(invisible(NULL))
  }
  if (!is.data.frame(selected)) {
    abort_digest(
      "Stage {id}: {.field selected} must be a data frame or NULL.",
      "malformed"
    )
  }
  missing_cols <- setdiff(digest_selected_cols, names(selected))
  if (length(missing_cols) > 0) {
    abort_digest(
      "Stage {id}: {.field selected} is missing column{?s}
       {.field {missing_cols}}.",
      "malformed"
    )
  }
  if (!all(selected$pool_id %in% pools$pool_id)) {
    abort_digest(
      "Stage {id}: {.field selected} references pools that are not in
       the pool registry.",
      "broken_link"
    )
  }
  if (!is_id_vector(selected$unit_id)) {
    abort_digest(
      "Stage {id}: selected {.field unit_id} must be integers without
       NA.",
      "field"
    )
  }
  if (!is_null(units)) {
    pos <- match(selected$unit_id, units$unit_id)
    if (anyNA(pos)) {
      abort_digest(
        "Stage {id}: {.field selected} references units that are not
         in the units table.",
        "broken_link"
      )
    }
    if (!all(units$pool_id[pos] == selected$pool_id)) {
      abort_digest(
        "Stage {id}: {.field selected} places units in a different
         pool than the units table.",
        "broken_link"
      )
    }
  }
  if (!is_id_vector(selected$occurrence) || any(selected$occurrence < 1)) {
    abort_digest(
      "Stage {id}: {.field occurrence} must be positive integers.",
      "trace"
    )
  }

  replicate <- selected[["replicate"]]
  if (is_null(replicate)) {
    replicate <- rep(1L, nrow(selected))
  } else if (!is_id_vector(replicate) || any(replicate < 1)) {
    abort_digest(
      "Stage {id}: {.field replicate} must be positive integers.",
      "trace"
    )
  }
  key <- paste(
    replicate,
    selected$pool_id,
    selected$unit_id,
    selected$occurrence
  )
  if (anyDuplicated(key)) {
    abort_digest(
      "Stage {id}: duplicated selected occurrences (same replicate,
       pool, unit, occurrence).",
      "duplicate_id"
    )
  }
  if (
    stage$chance_kind == "inclusion_probability" &&
      any(selected$occurrence != 1L)
  ) {
    abort_digest(
      "Stage {id}: a without-replacement stage cannot select the same
       unit more than once ({.field occurrence} > 1).",
      "trace"
    )
  }
  if ("sample_row" %in% names(selected)) {
    row <- selected$sample_row
    if (!is_id_vector(row) || any(row < 1)) {
      abort_digest(
        "Stage {id}: {.field sample_row} must be positive integers.",
        "trace"
      )
    }
  }
  if ("key" %in% names(selected)) {
    key <- selected[["key"]]
    if (!is.character(key) || anyNA(key)) {
      abort_digest(
        "Stage {id}: selected {.field key} must be character without
         NA.",
        "trace"
      )
    }
  }

  # Trace rows equal realized occurrences unless replicates differ by pool.
  n_reps <- length(unique(replicate))
  if (n_reps <= 1L) {
    counts <- table(selected$pool_id)
    traced <- as.integer(counts[
      match(as.character(pools$pool_id), names(counts))
    ])
    traced[is.na(traced)] <- 0L
    realized <- pools$n_realized
    bad <- !is.na(realized) & realized != traced
    if (any(bad)) {
      abort_digest(
        "Stage {id}: {.field n_realized} does not match the selected
         trace for {cli::qty(sum(bad))}pool{?s} {.val {pools$pool_id[bad]}}.",
        "allocation"
      )
    }
  }
  invisible(NULL)
}

#' Read the frame digest of an executed sample
#'
#' Low-level accessor to the frame digest that `execute()` records.
#' Returns `NULL` when the sample carries no digest. When a digest is
#' present, its effective status is computed lazily: the stored digest
#' is immutable, and a sample that no longer matches its executed
#' realization (per the sealed integrity record) reports status
#' `"invalidated"` without the digest itself being rewritten. Adding
#' analysis columns does not touch protected columns and therefore
#' does not invalidate.
#'
#' This is an extension API for packages that build on the digest
#' (such as samplens, which draws it as a sampling card). The version
#' field of the stored digest is validated before returning. The list
#' structure of the returned digest is internal and versioned: it may
#' change between samplyr releases, so extension packages should pin a
#' minimum samplyr version. [frame_summary()] is the stable tabular
#' interface for everyone else.
#'
#' @param x A `tbl_sample` object produced by [execute()].
#' @return The frame digest list, or `NULL` when none is recorded.
#' @family extension APIs
#' @seealso [frame_summary()]
#' @examples
#' sample <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 20) |>
#'   execute(bfa_eas, seed = 1)
#'
#' digest <- get_frame_digest(sample)
#' names(digest)
#' digest$status
#'
#' # NULL for anything that is not an executed sample
#' get_frame_digest(bfa_eas)
#' @export
get_frame_digest <- function(x) {
  if (!is_tbl_sample(x)) {
    return(NULL)
  }
  meta <- attr(x, "metadata")
  digest <- meta$frame_digest
  if (is_null(digest)) {
    return(NULL)
  }
  check_frame_digest_version(digest$version)
  # One replicate filtered from a stack reads only its own traces.
  if (is_null(meta$extracted_from)) {
    r <- extracted_replicate_id(x)
    if (!is_null(r)) {
      digest <- scope_digest_to_replicate(digest, r)
    }
  }
  if (
    !identical(digest$status, "invalidated") &&
      !sample_realization_status(x)$ok
  ) {
    digest$status <- "invalidated"
  }
  digest
}

#' Cut a replicated digest to one replicate
#'
#' Keeps the selected traces of replicate `r`, with their `replicate` column,
#' which `joint_expectation()` reads to place the rows, and recounts each
#' pool's `n_realized` from them. A stage without replicate traces, as the
#' stages a replicated multi-stage digest leaves out, is kept as recorded.
#' @noRd
scope_digest_to_replicate <- function(digest, r) {
  if (is_null(digest) || length(digest$stages) == 0L) {
    return(digest)
  }
  digest$stages <- lapply(digest$stages, function(st) {
    sel <- st$selected
    if (is_null(sel) || !"replicate" %in% names(sel)) {
      return(st)
    }
    sel <- sel[sel$replicate == r, , drop = FALSE]
    st$selected <- sel
    if (!is_null(st$pools) && "n_realized" %in% names(st$pools)) {
      st$pools$n_realized <- tabulate(
        match(sel$pool_id, st$pools$pool_id),
        nrow(st$pools)
      )
    }
    st
  })
  digest
}

#' Summarize the population structure recorded with a sample
#'
#' An executed sample can carry a frame digest, a compact record of the
#' frames, selection pools, resolved selection chances, and allocation
#' that each stage encountered at execution time. `frame_summary()`
#' turns that record into tibbles, so the structure of the selection
#' stays readable after the original frame has gone away.
#'
#' @param x A `tbl_sample` produced by [execute()] that carries a
#'   frame digest, or a `sampling_design` restored by [read_design()]
#'   from a file written from an executed sample. That file's execution
#'   receipt carries the digest, so it supports next-round planning
#'   without the frame or the sample. With `frame`, any complete
#'   `sampling_design` will do.
#' @param frame Optional frame on which to preview what the design
#'   *would* do, in a form [execute()] accepts: one data frame for a
#'   shared hierarchy, or an ordered list of stage registers. No
#'   sampling is performed, no random numbers are drawn, and
#'   `.Random.seed` is left as it was. See "Previewing a design" below.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param stages An integer vector of stage numbers to report, or
#'   `NULL` (default) for all recorded stages. With `frame`, only the
#'   stages up to the last one named are resolved, so the frame needs the
#'   variables of those stages only, as [execute()] does with `stages`.
#' @param scope Denominator basis for population sizes and take rates.
#'   `"eligible"` (default) counts the units eligible for the recorded
#'   execution. `"universe"` reports denominators only where the digest
#'   covers the full population hierarchy. A denominator the recorded
#'   scope cannot support is `NA`, never invented.
#' @param detail Resolution of the report: `"stage"` (one row per
#'   stage), `"pool"` (one row per selection pool and realization), or
#'   `"unit"` (one row per population unit, only for stages that
#'   retained a unit-level representation).
#'
#' @return A tibble. Its `scope` column states how complete the
#'   underlying representation is (`"eligible"`, `"universe"`,
#'   `"conditional"`, `"partial"`, or `"unknown"`).
#'
#'   For `detail = "stage"`, one row per stage with `stage`, `unit_level`,
#'   `scope`, `chance_kind`, `probabilities`, `storage`, `n_pools`, `n_capped`,
#'   `N`, `n_target`, `n_expected`, `n_certainty`, `n_moved`, `n_tied`,
#'   `n_realized`, and `take_rate`. `n_capped` counts the stage's pools whose
#'   `capped` is `TRUE` at `detail = "pool"`, and is `NA` when any of them is
#'   `NA`. Like `n_pools`, it counts pools without weighting, so in a preview it
#'   counts candidate pools. `n_moved` is the number of units an allocation
#'   method moved away from strata it saturated, which `n_target` no longer
#'   shows. A preview reports it, rolled up like `n_target`. It is `NA` for a
#'   stage without an allocation method and on a recorded digest, which does not
#'   keep it. `n_tied` counts the pools marked `tied` at `detail = "pool"`,
#'   without weighting, and is `NA` in the same cases. `n_certainty` adds up the
#'   pools' `n_certainty`, rolled up like `n_target`. A design that sets
#'   `reserve` in [draw()] adds `n_reserve`, the reserve units its pools list
#'   after their take, rolled up like `n_target`. `n_expected` and `n_realized`
#'   then count the whole list, take and reserve. A design that sets
#'   `variance_strata` in [stratify_by()] adds `n_variance_strata`, the variance
#'   strata holding units drawn outside certainty, read from the frame in a
#'   preview and from the sample's rows otherwise. It is `NA` for a stage that
#'   declares none, for a design restored with a receipt, which holds no rows,
#'   and when the grouping does not fit the frame.
#'
#'   For `detail = "pool"`, one row per selection pool and realization
#'   with `stage`, `pool_id`, `replicate`, `parent_unit`, `pool_key`, any
#'   stratum label columns, `N`, `n_target`, `n_expected`, `n_certainty`,
#'   `n_realized`, `scope`, `chance_status`, `chance` (the constant per-unit
#'   chance where one applies, `NA` otherwise), `take_rate`, `capped`, and
#'   `tied`, and `n_reserve` when the design sets `reserve`.
#'   `replicate` is `1` for an ordinary execution. `pool_key` names the
#'   pool in the frame's values, its parent path then its stratum, as the
#'   `pool_keys` field of a condition from [execute()] does. Only a
#'   preview can name pools, so it is `NA` on a recorded digest, and on a
#'   first-stage pool without strata. In a replicated execution, `pool_id`
#'   identifies the shared structural pool and the key is `stage`,
#'   `pool_id`, and `replicate`. Stratum columns are `NA` for stages that
#'   do not use them.
#'
#'   `capped` marks a pool that could not supply the executable target
#'   it was given. It is always `FALSE` on a random-size stage, and `NA`
#'   for a shortfall when no design is available to record which kind of
#'   stage it is. A stratum that an allocation method had already
#'   reduced to its population is `FALSE`, because `n_target` records
#'   the post-redistribution target. `execute()` reports that event as
#'   `samplyr_message_allocation_capped` or, when the stage takes
#'   everything within reach, `samplyr_warning_census` (see
#'   [execution_conditions]).
#'
#'   `n_certainty` counts the units of a pool whose chance is 1, so a
#'   pool taken whole counts all of its units. Before the draw it shows
#'   which pools a fixed-size PPS stage will take units from with
#'   certainty (see the certainty section of [draw()]). After the draw it
#'   comes from the stored chances or from the sample's `.certainty_k`
#'   column, and it is `NA` when neither is available. A stage drawn with
#'   replacement or minimum replacement has expected hits for chances, so
#'   it counts the units its certainty rule took, and is `NA` without a
#'   rule.
#'
#'   `tied` marks a pool whose allocated take was decided by a tie in the
#'   rounding: its remainder equals that of a stratum on the other side of
#'   the cut, and the rule in [stratify_by()] chose which got the extra
#'   unit. A preview reports it under an allocation method, and it is `NA`
#'   otherwise and on a recorded digest.
#'
#'   For `detail = "unit"`, one row per population unit of each stage
#'   that stored units, with `stage`, `pool_id`, `unit_id`,
#'   `unit_order`, `chance`, `is_certainty`, `n_descendants`,
#'   `is_selected`, and `n_hits`. Stages that stored only a constant or a
#'   chance distribution contribute no rows, and requesting such a stage
#'   explicitly is an error.
#'
#' @details
#' `take_rate` is `n_realized / N`, not an inclusion probability, and
#' the two differ for unequal-probability designs. `chance_kind` states
#' what the recorded chances mean: first-order inclusion probabilities
#' for without-replacement stages, expected hits for with-replacement
#' stages. `probabilities` is the stage's probability tier (see
#' [sample_columns]): `"exact"` when the recorded chances equal the
#' design's true first-order chances, `"approximate"` when the method
#' achieves them only to a documented approximation, and `NA` for
#' digests recorded before the field existed.
#'
#' The allocation columns distinguish three quantities:
#'
#' - `n_target` is the nominal count requested by the design, before
#'   execution-time population limits, probability capping, or
#'   certainty overflow. For a random-size design specified with
#'   `frac`, it is `N * frac` and may be fractional.
#' - `n_expected` is the sum of the final resolved inclusion
#'   probabilities or expected hits. Probability capping or other
#'   feasibility adjustments can make it differ from `n_target`.
#' - `n_realized` is the number of selected units or occurrences.
#'
#' The three often coincide for a feasible fixed-size design. Under
#' Bernoulli and Poisson sampling, `n_realized` varies around
#' `n_expected` and `n_target` keeps the nominal expectation.
#' `n_target` is `NA` only when no nominal count can be recovered, as
#' from an older digest or a method with unspecified target semantics.
#'
#' In a replicated execution, stage detail reports the realized
#' allocation when every replicate shares it, and `NA` for `n_realized`
#' and `take_rate` otherwise. Pool detail has one row per pool and
#' replicate even when the replicates agree, with population and design
#' columns repeated, so select one replicate before using it as a
#' next-round planning frame. Unit detail spans the stacked replicates:
#' `is_selected` marks units selected in at least one and `n_hits`
#' counts occurrences across all, so a without-replacement unit can show
#' `n_hits > 1`. The per-replicate trace is the `replicate` column of
#' the digest's selected units. A replicated multi-stage execution
#' records only the stage prefix every replicate shares, because
#' later-stage pools hang off each replicate's own selected parents, and
#' `frame_summary()` says so.
#'
#' A materialized occasion carries the digest of the realization it was
#' activated from: its master's, or, while the master's later stages are
#' drawn one occasion at a time, the master's stages and the pools of the
#' cohorts or periods it takes. A master whose panels hold several cohorts
#' records every cohort drawn so far, its pools keyed by the occasion the
#' cohort opened at. Stage detail then has a `cohort` column and one row
#' per cohort of a stage drawn by cohort, and pool detail a `cohort`
#' column. Both also have `n_excluded`, the units of the listing that the
#' cohort left out because earlier cohorts drew them (see
#' [panel_assignment]). These columns are absent otherwise.
#'
#' A digest whose sample was modified after execution (rows, weights,
#' or design columns changed) is reported as invalidated and refused.
#'
#' @section Previewing a design:
#' With `frame`, every selection pool is enumerated and every chance
#' resolved, but nothing is selected. An allocation can be inspected
#' before it is committed to, and a design restored from a file can be
#' checked against next occasion's frame. `n_realized` and `take_rate` are
#' `NA`, as are `is_selected` and `n_hits` at `detail = "unit"`. Every
#' other column, and the shape of the table, matches a recorded digest,
#' so the two are directly comparable.
#'
#' A frame of primary units can be previewed before the frames below it
#' exist. `frame_summary(design, frame, stages = 1)` checks the chances of
#' the first stage, certainty included, on a frame that lacks the cluster
#' or size variables of later stages.
#'
#' At `detail = "pool"`, a stage below a clustered stage reports one pool
#' per *candidate* parent, and its `n_target` is what that stage would
#' take **given that parent is selected**, such as how many households
#' to list in a selected cluster. At `detail = "stage"`, those pools are
#' rolled up weighted by the probability each parent is selected, so the
#' row reports the **expected** stage size rather than the total over
#' every candidate. A design taking 10 of 100 clusters and 5 units in
#' each reports `n_target = 50` at stage 2, not 500. With fixed stage
#' sizes this is also the exact size. Where per-parent takes vary (`frac`
#' over unequal clusters, for instance) the realized size varies around
#' it.
#'
#' Not every design can be previewed. A stage below a with-replacement
#' stage is refused, because the number of times each parent is hit is
#' random, and so is a design whose non-final stage selects elements,
#' which cannot be executed either.
#'
#' @examples
#' frame <- data.frame(
#'   id = 1:20,
#'   stratum = rep(c("A", "B"), each = 10)
#' )
#'
#' # Fixed-size allocation: target, expectation, and realization agree.
#' fixed <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3) |>
#'   execute(frame, seed = 42)
#' frame_summary(fixed)
#' allocation_columns <- c(
#'   "stage", "pool_id", "replicate", "stratum", "N",
#'   "n_target", "n_expected", "n_realized", "take_rate"
#' )
#' fixed_pools <- frame_summary(fixed, detail = "pool")
#' print(fixed_pools[allocation_columns], width = Inf)
#'
#' # The same report before anything is drawn: pass the frame instead.
#' # Nothing is selected and no random numbers are used, so an allocation
#' # can be checked before it is committed to.
#' planned <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = 3)
#' frame_summary(planned, frame)
#' print(
#'   frame_summary(planned, frame, detail = "pool")[allocation_columns],
#'   width = Inf
#' )
#'
#' # A short pool before drawing: one of three villages holds fewer
#' # households than the take of 4, and the preview names it.
#' villages <- data.frame(
#'   village = rep(c("v1", "v2", "v3"), c(6, 3, 8)),
#'   household = 1:17
#' )
#' two_stage <- sampling_design() |>
#'   add_stage("Villages") |>
#'   cluster_by(village) |>
#'   draw(n = 2) |>
#'   add_stage("Households") |>
#'   draw(n = 4)
#' frame_summary(two_stage, villages)[c("stage", "n_pools", "n_capped")]
#' short <- frame_summary(two_stage, villages, detail = "pool")
#' short[short$capped, c("stage", "pool_key", "N", "n_target")]
#'
#' # Random-size allocation: one scalar row per pool and replicate.
#' random_sample <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(frac = 0.3, method = "bernoulli", on_empty = "silent") |>
#'   execute(frame, seed = 42, reps = 3)
#' random_pools <- frame_summary(random_sample, detail = "pool")
#' print(random_pools[allocation_columns], width = Inf)
#'
#' # Probability capping can make the resolved expectation smaller
#' # than the nominal target.
#' pps_frame <- data.frame(id = 1:20, mos = c(100, rep(1, 19)))
#' capped <- sampling_design() |>
#'   draw(n = 5, method = "pps_poisson", mos = mos, on_empty = "silent") |>
#'   execute(pps_frame, seed = 42)
#' capped_pool <- frame_summary(capped, detail = "pool")
#' print(
#'   capped_pool[c("N", "n_target", "n_expected", "n_realized")],
#'   width = Inf
#' )
#'
#' # Full digests support anonymous unit-level inspection.
#' full <- sampling_design() |>
#'   draw(n = 5, method = "pps_brewer", mos = id) |>
#'   execute(frame, seed = 42, frame_digest = "full")
#' head(frame_summary(full, detail = "unit"))
#'
#' # Before drawing, the pools a PPS stage will take units from with
#' # certainty. Poura's largest urban EA holds more than 1/12 of its
#' # households, so 12 EAs drawn by size include it for sure.
#' poura <- subset(bfa_eas, commune == "Poura" & urban_rural == "Urban")
#' by_size <- sampling_design() |>
#'   draw(n = 12, method = "pps_systematic", mos = households)
#' frame_summary(by_size, poura, detail = "pool")[
#'   c("N", "n_target", "n_certainty")
#' ]
#'
#' @seealso [execute()], [validate_frame()]
#' @family diagnostics
#' @export
frame_summary <- function(
  x,
  frame = NULL,
  ...,
  stages = NULL,
  scope = c("eligible", "universe"),
  detail = c("stage", "pool", "unit")
) {
  check_keyword_args(enquos(...), c("stages", "scope", "detail"))
  scope <- with_error_class(
    rlang::arg_match(scope),
    "samplyr_error_summary_argument"
  )
  detail <- with_error_class(
    rlang::arg_match(detail),
    "samplyr_error_summary_argument"
  )

  # A supplied frame requests an ex-ante preview of the resolved design.
  exante <- !is_null(frame)
  if (exante) {
    design <- if (is_tbl_sample(x)) {
      get_design(x)
    } else if (is_sampling_design(x)) {
      x
    } else {
      abort_samplyr(
        "{.arg x} must be a {.cls sampling_design} or a {.cls tbl_sample}.",
        class = "samplyr_error_design_expected"
      )
    }
    depth <- if (!is_null(stages)) {
      max(normalize_stage_selector(
        stages,
        seq_along(design$stages),
        what = "stages of this design"
      ))
    }
    digest <- resolve_exante_digest(
      design,
      frame,
      depth = depth,
      call = current_env()
    )
    out <- frame_summary_report(
      x,
      digest,
      stages,
      scope,
      detail,
      exante = TRUE
    )
    return(frame_summary_variance_strata(out, design, detail, function(k) {
      stage_frame <- variance_strata_stage_frame(frame, k)
      if (is_null(stage_frame)) {
        NA_integer_
      } else {
        count_declared_variance_strata(design, k, stage_frame)
      }
    }))
  }

  if (is_tbl_sample(x)) {
    # One replicate filtered from a stack is reported as a sample of its own.
    x <- normalize_extracted_replicate(x)
    digest <- get_frame_digest(x)
    occasion <- attr(x, "metadata")[["occasion"]]
    if (is_null(digest) && !is_null(occasion)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "The master it was materialized from records none, which a
                 master executed with {.code frame_digest = \"none\"} does
                 not.",
          "i" = "Pass {.arg frame} to report what the design would do
                 instead of what it did."
        ),
        class = "samplyr_error_no_digest"
      )
    }
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "No frame digest is recorded on this sample.",
          "i" = "It was executed with {.code frame_digest = \"none\"}.",
          "i" = "Pass {.arg frame} to report what the design would do
                 instead of what it did."
        ),
        class = "samplyr_error_no_digest"
      )
    }
  } else if (is_sampling_design(x)) {
    # Restored designs may carry the receipt digest for next-round planning.
    digest <- attr(x, "execution")$frame_digest
    if (is_null(digest)) {
      abort_samplyr(
        c(
          "This design carries no execution receipt with a frame
           digest.",
          "i" = "Only designs restored by {.fn read_design} from a
                 file written from an executed sample carry one.",
          "i" = "Pass {.arg frame} to report what this design would do
                 against it, without executing."
        ),
        class = "samplyr_error_no_digest"
      )
    }
  } else {
    abort_samplyr(
      "{.arg x} must be a {.cls tbl_sample} produced by
       {.fn execute}, or a {.cls sampling_design} restored by
       {.fn read_design} with an execution receipt.",
      class = "samplyr_error_design_expected"
    )
  }
  if (identical(digest$status, "invalidated")) {
    abort_samplyr(
      c(
        "The frame digest on this sample is invalidated.",
        "x" = "The sample no longer matches its executed realization,
               so the digest no longer describes it.",
        "i" = "Re-run {.fn execute} to obtain a sample with a valid
               digest."
      ),
      class = "samplyr_error_digest_invalidated"
    )
  }

  out <- frame_summary_report(x, digest, stages, scope, detail, exante = FALSE)
  design <- if (is_tbl_sample(x)) get_design(x) else x
  rows <- is_tbl_sample(x) && length(sample_modifications(x)) == 0L
  frame_summary_variance_strata(out, design, detail, function(k) {
    counts <- if (rows) summary_variance_strata(x, design, k)
    if (is_null(counts)) NA_integer_ else counts$n_groups
  })
}

#' Add the count of declared variance strata to a stage report
#'
#' Only when the design declares them, as `n_reserve` follows `reserve`.
#' `count(k)` gives the count for stage k.
#' @noRd
frame_summary_variance_strata <- function(out, design, detail, count) {
  if (!identical(detail, "stage") || !design_declares_variance_strata(design)) {
    return(out)
  }
  out$n_variance_strata <- vapply(
    out$stage,
    function(k) {
      if (is_null(design$stages[[k]]$strata$variance_strata)) {
        NA_integer_
      } else {
        as.integer(count(k))
      }
    },
    integer(1)
  )
  out
}

#' Select the requested stages and format one digest at the requested detail
#'
#' Shared by the recorded and the ex-ante paths so a preview and a post-hoc
#' summary cannot drift in shape. `exante` is passed rather than inferred: an
#' ex-ante digest is `status = "complete"` with no selected trace and every
#' pool design-resolved, which a partial or empty realization can also
#' resemble, and only the caller knows which it built.
#' @noRd
frame_summary_report <- function(
  x,
  digest,
  stages,
  scope,
  detail,
  exante = FALSE
) {
  rlang::local_error_call(caller_env())
  stage_records <- digest$stages
  stage_ids <- vapply(stage_records, function(s) s$stage_id, integer(1))
  execution <- if (exante) {
    list()
  } else if (is_tbl_sample(x)) {
    attr(x, "metadata")
  } else {
    attr(x, "execution")
  }
  # A receipt of one replicate records the stack's reps beside it.
  n_reps <- execution$reps %||% 1L
  if (!is_null(execution[["replicate"]])) {
    n_reps <- 1L
  }
  replicate_ids <- seq_len(as.integer(n_reps))

  # Replicated digests share only the common stage prefix.
  dropped <- if (!exante && is_tbl_sample(x)) {
    setdiff(get_stages_executed(x), stage_ids)
  } else {
    integer(0)
  }
  replicated <- !exante && is_tbl_sample(x) && has_multiple_replicates(x)
  if (length(dropped) > 0 && is_null(stages)) {
    cli::cli_inform(
      c(
        "The digest records {cli::qty(length(stage_ids))} stage{?s}
       {.val {stage_ids}} of the {length(get_stages_executed(x))}
       executed.",
        "i" = if (replicated) {
          "Later stages are replicate-specific, execute with
         {.code reps = 1} for a full-depth digest."
        } else {
          "The remaining stages are not part of this manifest."
        }
      ),
      class = "samplyr_message_digest_partial"
    )
  }

  if (!is_null(stages)) {
    unknown <- if (is.numeric(stages)) setdiff(stages, stage_ids) else integer()
    if (length(unknown) > 0 && replicated && any(unknown %in% dropped)) {
      abort_samplyr(
        c(
          "{.arg stages} names {cli::qty(length(unknown))}stage{?s}
           {.val {unknown}}, which {?is/are} not recorded in the frame
           digest.",
          "i" = "Recorded stages: {.val {stage_ids}}.",
          "i" = "Later stages are replicate-specific, execute with
                 {.code reps = 1} for a full-depth digest."
        ),
        class = "samplyr_error_stage_selector"
      )
    }
    stages <- normalize_stage_selector(
      stages,
      stage_ids,
      what = "stages recorded in the frame digest"
    )
    stage_records <- stage_records[stage_ids %in% stages]
  }

  # An unmodified sample still holds the rows its digest points at.
  recorded_sample <- if (
    !exante && is_tbl_sample(x) && length(sample_modifications(x)) == 0L
  ) {
    x
  }

  switch(
    detail,
    stage = frame_summary_stage(
      stage_records,
      scope,
      random_size = stage_random_size(x, stage_records),
      moved = attr(digest, "exante_pool_moved"),
      tied = attr(digest, "exante_pool_tied"),
      certain = attr(digest, "exante_pool_certain"),
      sample = recorded_sample,
      exante = exante
    ),
    pool = frame_summary_pool(
      stage_records,
      scope,
      replicate_ids,
      random_size = stage_random_size(x, stage_records),
      labels = attr(digest, "exante_pool_labels"),
      tied = attr(digest, "exante_pool_tied"),
      certain = attr(digest, "exante_pool_certain"),
      sample = recorded_sample,
      exante = exante
    ),
    unit = frame_summary_unit(
      stage_records,
      explicit = !is_null(stages),
      exante = exante
    )
  )
}

#' Units with chance one in each pool of a stage
#'
#' A preview counts them as it resolves the chances. A recorded digest knows
#' them from its stored units or a constant chance. Otherwise the sample it
#' was recorded with does, since a unit with chance one is always selected.
#' Expected hits are not chances, so a with-replacement stage has none
#' unless a declared rule names them in its units.
#' @noRd
pool_certainty_counts <- function(s, certain = NULL, sample = NULL) {
  pools <- s$pools
  if (!is_null(certain)) {
    return(as.integer(certain[[s$stage_id]]))
  }
  # A stage drawn with replacement names its certainty units only under a
  # declared rule. Otherwise its counts are unknown. Without the units, the
  # sample's flags name them, and its chances are expected hits.
  named <- !is_null(s$units) &&
    "is_certainty" %in% names(s$units) &&
    !all(is.na(s$units$is_certainty))
  hits <- !identical(s$chance_kind, "inclusion_probability") && !named
  if (hits && !stage_declares_certainty(sample, s$stage_id)) {
    return(rep(NA_integer_, nrow(pools)))
  }
  if (!hits && !is_null(s$units) && "is_certainty" %in% names(s$units)) {
    hit <- !is.na(s$units$is_certainty) & s$units$is_certainty
    return(tabulate(
      match(s$units$pool_id[hit], pools$pool_id),
      nrow(pools)
    ))
  }
  if (!hits && identical(s$storage, "constant") && "chance" %in% names(pools)) {
    return(ifelse(
      is_certainty_probability(as.double(pools$chance)),
      as.integer(pools$N),
      0L
    ))
  }
  column <- paste0(".certainty_", s$stage_id)
  selected <- s$selected
  if (
    !is_null(sample) &&
      column %in% names(sample) &&
      ".sample_id" %in% names(sample) &&
      !is_null(selected) &&
      all(c("pool_id", "unit_id", "sample_row") %in% names(selected))
  ) {
    # `sample_row` is the `.sample_id` of the row, which survives reordering.
    in_rep <- rep(TRUE, nrow(sample))
    if ("replicate" %in% names(selected) && ".replicate" %in% names(sample)) {
      # Chance one is fixed by the design, so the first replicate holds
      # every such unit.
      selected <- selected[
        selected$replicate == selected$replicate[1],
        ,
        drop = FALSE
      ]
      in_rep <- sample$.replicate == selected$replicate[1]
    }
    ids <- sample$.sample_id[in_rep] - replicate_sample_id_offset(sample)
    rows <- which(in_rep)[match(selected$sample_row, ids)]
    flag <- sample[[column]][rows]
    hit <- !is.na(flag) & flag
    units <- unique(selected[hit, c("pool_id", "unit_id"), drop = FALSE])
    return(tabulate(match(units$pool_id, pools$pool_id), nrow(pools)))
  }
  rep(NA_integer_, nrow(pools))
}

#' Does a sample's stage declare a rule that takes units with certainty?
#' @noRd
stage_declares_certainty <- function(sample, stage_id) {
  if (!is_tbl_sample(sample)) {
    return(FALSE)
  }
  draw <- get_design(sample)$stages[[as.integer(stage_id)]]$draw_spec
  !is_null(draw) &&
    (has_certainty_rule(draw) || !is_null(draw$certainty_plan))
}

#' Sum that refuses to invent a total from incomplete parts
#' @noRd
sum_or_na <- function(values) {
  if (anyNA(values)) {
    return(NA_real_)
  }
  sum(as.double(values))
}

#' Does the recorded scope support a denominator under this basis?
#' @noRd
digest_scope_supports <- function(recorded, basis) {
  if (basis == "universe") {
    recorded == "universe"
  } else {
    recorded %in% c("eligible", "universe")
  }
}

#' Probability that each pool of each stage is reached
#'
#' An ex-ante digest enumerates a pool for every candidate parent, because no
#' selection has happened. Summing allocation quantities over all of them
#' answers a question nobody asked: with 10 of 100 clusters taking 5 each, the
#' unweighted total is 500, while the design draws 50. Weighting each pool by
#' the probability its parent is selected gives 50, which is what a stage roll
#' -up means ex ante.
#'
#' This is the faithful extension of the post-hoc rule rather than a new one.
#' There, allocation quantities sum over the pools the execution reached.
#' Here, over the pools it is expected to reach.
#'
#' The chain is a join, not a re-derivation: stage k's `units` table carries
#' the conditional chance of each unit, and stage k+1's `pools$parent_unit`
#' names the unit it hangs from. Every parent stage is a cluster stage (an
#' element parent is refused when the digest is built) and cluster stages
#' always retain their units, so the chain is always available.
#'
#' @return One numeric vector per stage, aligned with that stage's pools.
#' @noRd
exante_pool_weights <- function(stages) {
  weights <- vector("list", length(stages))
  parent_pi <- NULL
  for (k in seq_along(stages)) {
    s <- stages[[k]]
    pools <- s$pools
    w <- if (is_null(parent_pi)) {
      rep(1, nrow(pools))
    } else {
      # Unmatched parents contribute no weight.
      matched <- parent_pi[as.character(pools$parent_unit)]
      ifelse(is.na(matched), 0, matched)
    }
    weights[[k]] <- w

    # Carry each unit chance times its pool chance.
    parent_pi <- if (is_null(s$units)) {
      NULL
    } else {
      pool_w <- w[match(s$units$pool_id, pools$pool_id)]
      stats::setNames(s$units$chance * pool_w, s$units$unit_id)
    }
  }
  weights
}

#' @noRd
frame_summary_stage <- function(
  stages,
  scope,
  random_size = NULL,
  moved = NULL,
  tied = NULL,
  certain = NULL,
  sample = NULL,
  exante = FALSE
) {
  pool_weights <- if (exante) exante_pool_weights(stages) else NULL
  rows <- lapply(seq_along(stages), function(stage_pos) {
    s <- stages[[stage_pos]]
    pools <- s$pools
    rs <- if (is_null(random_size)) NA else random_size[[stage_pos]]
    capped <- capped_from_shortfall(
      as.double(pools$n_expected),
      as.double(pools$n_target),
      rs
    )
    pool_moved <- if (is_null(moved)) NA_real_ else moved[[s$stage_id]]
    pool_tied <- if (is_null(tied)) NA else tied[[s$stage_id]]
    # Weight ex-ante pools by parent selection chance.
    w <- if (is_null(pool_weights)) {
      as.numeric(pools$chance_status != "design_resolved")
    } else {
      pool_weights[[stage_pos]]
    }
    certainty <- pool_certainty_counts(s, certain, sample)
    # A stage drawn by cohort reports each cohort on its own row.
    groups <- if ("cohort" %in% names(pools)) {
      split(seq_len(nrow(pools)), pools$cohort)
    } else {
      list(seq_len(nrow(pools)))
    }
    pick <- function(v, i) if (length(v) == nrow(pools)) v[i] else v
    parts <- lapply(groups, function(i) {
      p <- pools[i, , drop = FALSE]
      wi <- pick(w, i)
      N <- if (identical(scope, "universe")) {
        if (identical(s$scope, "universe")) sum_or_na(p$N) else NA_real_
      } else if (digest_scope_supports(s$scope, scope)) {
        sum_or_na(p$N * wi)
      } else {
        NA_real_
      }
      # A preview has no realization to report or to divide by.
      n_realized <- if (exante) NA_real_ else sum_or_na(p$n_realized * wi)
      take_rate <- if (!is.na(N) && N > 0 && !is.na(n_realized)) {
        n_realized / N
      } else {
        NA_real_
      }
      tied_i <- pick(pool_tied, i)
      capped_i <- pick(capped, i)
      data.frame(
        stage = s$stage_id,
        cohort = if ("cohort" %in% names(p)) p$cohort[1L] else NA_integer_,
        unit_level = s$unit_level,
        scope = s$scope,
        chance_kind = s$chance_kind,
        probabilities = s$probabilities %||% NA_character_,
        storage = s$storage,
        n_pools = nrow(p),
        n_capped = if (anyNA(capped_i)) NA_integer_ else sum(capped_i),
        N = N,
        n_excluded = if ("n_excluded" %in% names(p)) {
          sum_or_na(p$n_excluded * wi)
        } else {
          NA_real_
        },
        n_target = sum_or_na(p$n_target * wi),
        n_reserve = if ("n_reserve" %in% names(p)) {
          sum_or_na(p$n_reserve * wi)
        } else {
          NA_real_
        },
        n_expected = sum_or_na(p$n_expected * wi),
        n_certainty = sum_or_na(pick(certainty, i) * wi),
        n_moved = sum_or_na(pick(pool_moved, i) * wi),
        # Counted like n_capped, without weighting.
        n_tied = if (all(is.na(tied_i))) NA_integer_ else sum(tied_i),
        n_realized = n_realized,
        take_rate = take_rate
      )
    })
    do.call(rbind, parts)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  if (all(is.na(out$cohort))) {
    out$cohort <- NULL
    out$n_excluded <- NULL
  }
  if (all(is.na(out$n_reserve))) {
    out$n_reserve <- NULL
  }
  as_tibble(out)
}

#' Which stages draw a random number of units
#'
#' `capped` compares the executable target with the population, and on a
#' random-size stage that comparison means something else entirely: a Poisson
#' pool reading `n_target = 40`, `n_expected = 21.3` has not run out of units,
#' it realizes around its target by construction. The design is the only place
#' that records which it is.
#'
#' A digest travels on its own and can be attached to a sample whose design is
#' shallower than the stages it records, so a stage the design does not reach
#' is unknown rather than an error.
#' @noRd
stage_random_size <- function(x, stages) {
  design <- if (is_tbl_sample(x)) {
    get_design(x)
  } else if (is_sampling_design(x)) {
    x
  } else {
    NULL
  }
  design_stages <- design$stages %||% list()

  vapply(
    stages,
    function(s) {
      id <- s$stage_id
      if (id < 1L || id > length(design_stages)) {
        return(NA)
      }
      spec <- design_stages[[id]]$draw_spec
      if (is_null(spec)) {
        return(NA)
      }
      is_random_size_method(spec)
    },
    logical(1)
  )
}

#' @noRd
frame_summary_pool <- function(
  stages,
  scope,
  replicate_ids = 1L,
  random_size = NULL,
  labels = NULL,
  tied = NULL,
  certain = NULL,
  sample = NULL,
  exante = FALSE
) {
  rows <- lapply(seq_along(stages), function(stage_idx) {
    s <- stages[[stage_idx]]
    rs <- if (is_null(random_size)) NA else random_size[[stage_idx]]
    pools <- s$pools
    # The digest is anonymous, so only a preview can name its pools.
    pool_key <- if (is_null(labels)) {
      rep(NA_character_, nrow(pools))
    } else {
      labels[[s$stage_id]]
    }
    pool_tied <- if (is_null(tied)) {
      rep(NA, nrow(pools))
    } else {
      tied[[s$stage_id]]
    }
    n_reps <- length(replicate_ids)
    pool_rows <- rep(seq_len(nrow(pools)), each = n_reps)
    row_reps <- rep(replicate_ids, times = nrow(pools))

    # Materialize stage by pool by replicate from one shared registry.
    selected <- s$selected
    if (exante) {
      # Use NA when nothing has been selected yet.
      n_realized <- rep(NA_real_, length(pool_rows))
    } else if (n_reps == 1L) {
      n_realized <- as.double(pools$n_realized)
    } else if (!is_null(selected) && "replicate" %in% names(selected)) {
      counts <- table(
        factor(selected$pool_id, levels = pools$pool_id),
        factor(selected$replicate, levels = replicate_ids)
      )
      n_realized <- as.double(as.vector(t(counts)))
    } else {
      # Support older common-count replicated digests.
      n_realized <- rep(as.double(pools$n_realized), each = n_reps)
    }

    supported <- digest_scope_supports(pools$scope, scope)
    if (identical(scope, "eligible")) {
      # An ineligible resolved pool has no take rate.
      supported <- supported & pools$chance_status != "design_resolved"
    }
    supported <- supported[pool_rows]
    take_rate <- ifelse(
      supported &
        !is.na(n_realized) &
        !is.na(pools$N[pool_rows]) &
        pools$N[pool_rows] > 0,
      n_realized / pools$N[pool_rows],
      NA_real_
    )
    chance <- if (
      identical(s$storage, "constant") && "chance" %in% names(pools)
    ) {
      as.double(pools$chance)
    } else {
      rep(NA_real_, nrow(pools))
    }
    out <- data.frame(
      stage = rep(s$stage_id, length(pool_rows)),
      pool_id = as.integer(pools$pool_id[pool_rows]),
      replicate = as.integer(row_reps),
      parent_unit = as.integer(pools$parent_unit[pool_rows]),
      cohort = if ("cohort" %in% names(pools)) {
        as.integer(pools$cohort[pool_rows])
      } else {
        NA_integer_
      },
      pool_key = pool_key[pool_rows],
      N = as.double(pools$N[pool_rows]),
      n_excluded = if ("n_excluded" %in% names(pools)) {
        as.double(pools$n_excluded[pool_rows])
      } else {
        NA_real_
      },
      n_target = as.double(pools$n_target[pool_rows]),
      n_reserve = if ("n_reserve" %in% names(pools)) {
        as.double(pools$n_reserve[pool_rows])
      } else {
        NA_real_
      },
      n_expected = as.double(pools$n_expected[pool_rows]),
      n_certainty = pool_certainty_counts(s, certain, sample)[pool_rows],
      n_realized = n_realized,
      scope = pools$scope[pool_rows],
      chance_status = pools$chance_status[pool_rows],
      chance = chance[pool_rows],
      take_rate = take_rate,
      # Derive capping from the post-cap expected count.
      capped = capped_from_shortfall(
        as.double(pools$n_expected[pool_rows]),
        as.double(pools$n_target[pool_rows]),
        rs
      ),
      tied = pool_tied[pool_rows]
    )
    strata <- s$strata %||% character(0)
    if (length(strata) > 0) {
      out <- cbind(out, pools[pool_rows, strata, drop = FALSE])
    }
    out
  })
  out <- bind_rows(rows)
  if (all(is.na(out$cohort))) {
    out$cohort <- NULL
    out$n_excluded <- NULL
  }
  if (all(is.na(out$n_reserve))) {
    out$n_reserve <- NULL
  }
  as_tibble(out)
}

#' Read a target shortfall as a population cap, given what is known about the
#' stage's size
#'
#' On a fixed-size stage a target the design could not honor is a cap. On a
#' random-size stage the same shortfall is the design's own arithmetic. When
#' the design is not available to say which, only the absence of a shortfall
#' is determinable, so a shortfall reports `NA` rather than guessing.
#' Scale-aware tolerance for comparing two allocation quantities
#'
#' Relative to the target, because a stratum taking 40,000 units carries more
#' floating-point noise than one taking 4. Floored so a zero target still has
#' a usable tolerance.
#' @noRd
shortfall_tolerance <- function(n_target) {
  eps <- sqrt(.Machine$double.eps)
  eps * pmax(1, abs(n_target))
}

#' @noRd
capped_from_shortfall <- function(n_expected, n_target, random_size) {
  # Allow floating-point differences between execution and preview.
  shortfall <- n_expected < n_target - shortfall_tolerance(n_target)
  if (isTRUE(random_size)) {
    return(rep(FALSE, length(shortfall)))
  }
  if (is.na(random_size)) {
    return(ifelse(shortfall, NA, FALSE))
  }
  shortfall
}

#' @noRd
frame_summary_unit <- function(stages, explicit, exante = FALSE) {
  rlang::local_error_call(caller_env())
  has_units <- vapply(
    stages,
    function(s) identical(s$storage, "units"),
    logical(1)
  )
  if (explicit && any(!has_units)) {
    no_units <- vapply(
      stages[!has_units],
      function(s) s$stage_id,
      integer(1)
    )
    abort_samplyr(
      c(
        "{cli::qty(length(no_units))}Stage{?s} {.val {no_units}} did not
         retain a unit-level representation.",
        "i" = "Their storage is a constant or a chance distribution;
               unit detail is unavailable, not inferred."
      ),
      class = "samplyr_error_digest_no_units"
    )
  }
  stages <- stages[has_units]
  rows <- lapply(stages, function(s) {
    units <- s$units
    hits <- integer(nrow(units))
    selected <- s$selected
    if (!is_null(selected) && nrow(selected) > 0) {
      counts <- table(selected$unit_id)
      pos <- match(as.character(units$unit_id), names(counts))
      hits <- ifelse(is.na(pos), 0L, as.integer(counts[pos]))
    }
    n_descendants <- if ("n_descendants" %in% names(units)) {
      as.integer(units$n_descendants)
    } else {
      rep(NA_integer_, nrow(units))
    }
    data.frame(
      stage = rep(s$stage_id, nrow(units)),
      pool_id = as.integer(units$pool_id),
      unit_id = as.integer(units$unit_id),
      unit_order = as.integer(units$unit_order),
      chance = as.double(units$chance),
      is_certainty = units$is_certainty,
      n_descendants = n_descendants,
      # A preview has no realized value.
      is_selected = if (exante) NA else hits > 0L,
      n_hits = if (exante) NA_integer_ else hits
    )
  })
  if (length(rows) == 0) {
    return(tibble::tibble(
      stage = integer(0),
      pool_id = integer(0),
      unit_id = integer(0),
      unit_order = integer(0),
      chance = double(0),
      is_certainty = logical(0),
      n_descendants = integer(0),
      is_selected = logical(0),
      n_hits = integer(0)
    ))
  }
  as_tibble(do.call(rbind, rows))
}
