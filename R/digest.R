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
  # A with-replacement stage names certainty units only under a declared rule.
  # Without units, the sample's flags name them and chances are expected hits.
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
  column <- stage_column("certainty", s$stage_id)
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

#' Does a stage declare a rule that takes some units with certainty?
#' @noRd
has_certainty_rule <- function(draw_spec) {
  !is_null(draw_spec$certainty_size) || !is_null(draw_spec$certainty_prop)
}
