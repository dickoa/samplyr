#' The frame columns one stage reads, by role
#'
#' Each role names its columns, the label its messages use, whether its
#' columns are judged together (`grouped`) and the value checks it runs.
#' `abort` words every refusal of the role when execution says it in one way.
#' `frame_var_issues()` collects every failure for `validate_frame()`, and
#' `validate_frame_vars()` stops at the first one before execution draws.
#' @noRd
frame_var_roles <- function(stage_spec) {
  draw_spec <- stage_spec$draw_spec
  role <- function(vars, label, checks, grouped = FALSE, abort = NULL) {
    list(
      vars = vars,
      label = label,
      checks = checks,
      grouped = grouped,
      abort = abort
    )
  }
  list(
    strata = role(
      stage_spec$strata$vars,
      "stratification",
      c("na", "key"),
      TRUE
    ),
    cluster = role(stage_spec$clusters$vars, "cluster", c("na", "key"), TRUE),
    mos = role(
      draw_spec$mos,
      "MOS",
      c("numeric", "na", "negative", "infinite")
    ),
    aux = role(draw_spec$aux, "auxiliary", c("numeric", "na", "infinite")),
    bounds = role(draw_spec$bounds, "count-bound", "na"),
    spread = role(
      draw_spec$spread,
      "spatial coordinate",
      c("numeric", "finite"),
      abort = "Spatial coordinate variable {.var {vars}} must be finite numeric with no missing values"
    ),
    control = role(
      extract_control_vars(draw_spec$control),
      "control",
      character(0),
      TRUE
    ),
    prn = role(draw_spec$prn, "PRN", c("numeric", "na", "range"))
  )
}

#' Value checks a frame column can fail
#'
#' `fails` is TRUE when the values break the rule. `message` builds the text
#' from the role label, and `abort` replaces it where execution words the
#' refusal differently. `numeric` gates the checks after it.
#' @noRd
frame_var_checks <- list(
  numeric = list(
    fails = function(x) !is.numeric(x),
    message = function(label, grouped) {
      paste0(
        label,
        " variable {.var {vars}} must be numeric, not {.cls {actual_class}}"
      )
    }
  ),
  na = list(
    fails = anyNA,
    message = function(label, grouped) {
      if (grouped) {
        paste0(label, " variable{?s} {.var {vars}} contain{?s/} NA values")
      } else if (identical(label, "PRN")) {
        paste0(
          label,
          " variable {.var {vars}} contains NA values (every unit needs its",
          " own value, new units included)"
        )
      } else {
        paste0(label, " variable {.var {vars}} contains NA values")
      }
    }
  ),
  negative = list(
    fails = function(x) any(x < 0, na.rm = TRUE),
    message = function(label, grouped) {
      paste0(label, " variable {.var {vars}} contains negative values")
    }
  ),
  infinite = list(
    fails = function(x) any(is.infinite(x)),
    message = function(label, grouped) {
      paste0(label, " variable {.var {vars}} contains infinite values")
    }
  ),
  range = list(
    fails = function(x) any(x <= 0, na.rm = TRUE) || any(x >= 1, na.rm = TRUE),
    message = function(label, grouped) {
      paste0(label, " variable {.var {vars}} must have values in (0, 1)")
    },
    abort = "PRN variable {.var {vars}} must have values in the open interval (0, 1)"
  ),
  finite = list(
    fails = function(x) anyNA(x) || any(!is.finite(x)),
    message = function(label, grouped) {
      paste0(
        label,
        " variable {.var {vars}} must be finite with no missing values"
      )
    }
  ),
  key = list(
    fails = function(x) !is_null(key_precision_clash(x)),
    message = function(label, grouped) {
      "{.var {vars}} ha{?s/ve} distinct values that would have the
         same grouping key"
    }
  )
)

#' Every value check one stage makes against one frame
#'
#' Split out so the shared-frame form and the ordered-register form apply the
#' same checks. A register form differs only in which frame each stage is
#' judged against. Returns formatted bullets for `report_validation_issues()`.
#' @noRd
frame_var_issues <- function(
  stage_spec,
  frame,
  stage_idx,
  roles = frame_var_roles(stage_spec)
) {
  stage <- stage_spec$label %||% paste("Stage", stage_idx)
  issue <- function(template, vars, actual_class = NULL) {
    paste0(stage, ": ", cli::format_inline(template))
  }
  issues <- character(0)
  whole <- if (!is_null(roles$mos)) size_free_rows(frame, stage_spec)
  for (name in names(roles)) {
    role <- roles[[name]]
    if (length(role$vars) == 0L) {
      next
    }
    groups <- if (role$grouped) list(role$vars) else as.list(role$vars)
    for (vars in groups) {
      missing <- setdiff(vars, names(frame))
      if (length(missing) > 0L) {
        template <- if (role$grouped) {
          paste0("missing ", role$label, " variable{?s}: {.val {vars}}")
        } else {
          paste0("missing ", role$label, " variable: {.var {vars}}")
        }
        issues <- c(issues, issue(template, missing))
        next
      }
      for (check in role$checks) {
        spec <- frame_var_checks[[check]]
        size_na <- name == "mos" && check == "na"
        failing <- Filter(
          function(v) {
            spec$fails(if (size_na) frame[[v]][!whole] else frame[[v]])
          },
          vars
        )
        if (length(failing) == 0L) {
          next
        }
        template <- spec$message(role$label, role$grouped)
        issues <- c(
          issues,
          issue(template, failing, class(frame[[failing[[1]]]])[[1]])
        )
        if (check == "numeric") break
      }
    }
  }
  issues
}

#' The rows of a stage's frame whose measure of size sets no chance
#'
#' The rows of strata taken whole. All `FALSE` when the stage reads no size
#' or its strata cannot be read yet, which other checks report.
#' @noRd
size_free_rows <- function(frame, stage_spec) {
  none <- logical(nrow(frame))
  strata <- stage_spec$strata$vars
  if (
    is_null(stage_spec$draw_spec$mos) ||
      !all(strata %in% names(frame))
  ) {
    return(none)
  }
  tryCatch(
    take_all_rows(frame, strata, stage_spec$draw_spec),
    error = function(e) none
  )
}

#' Missing values in the strata and cluster columns a stage reads
#'
#' The NA check of `frame_var_issues()` alone, on the columns the frame holds.
#' @noRd
frame_var_na_issues <- function(stage_spec, frame, stage_idx) {
  roles <- frame_var_roles(stage_spec)[c("strata", "cluster")]
  for (r in names(roles)) {
    roles[[r]]$vars <- intersect(roles[[r]]$vars, names(frame))
    roles[[r]]$checks <- "na"
  }
  frame_var_issues(stage_spec, frame, stage_idx, roles = roles)
}

#' Report validation issues
#' @noRd
report_validation_issues <- function(issues) {
  names(issues) <- rep("x", length(issues))
  abort_samplyr(
    c("Frame validation failed:", cli_literal(issues)),
    class = "samplyr_error_frame_invalid",
    call = NULL
  )
}

#' Refuse a frame on the first failure of one role's checks
#' @noRd
abort_frame_var <- function(frame, role, checks = role$checks, call) {
  if (length(role$vars) == 0L) {
    return(invisible(NULL))
  }
  groups <- if (role$grouped) list(role$vars) else as.list(role$vars)
  for (vars in groups) {
    for (check in checks) {
      if (check == "key") {
        for (v in vars) {
          check_key_precision(
            frame[[v]],
            v,
            call = call,
            loc = unique_key_loc(frame, v)
          )
        }
        next
      }
      spec <- frame_var_checks[[check]]
      failing <- Filter(function(v) spec$fails(frame[[v]]), vars)
      if (length(failing) == 0L) {
        next
      }
      vars <- failing
      # Read by the type templates through cli.
      actual_class <- class(frame[[failing[[1]]]])[[1]]
      template <- role$abort %||%
        spec$abort %||%
        upper_first(spec$message(role$label, role$grouped))
      abort_samplyr(
        template,
        call = call,
        class = "samplyr_error_frame_invalid"
      )
    }
  }
  invisible(NULL)
}

#' Refuse a frame whose columns cannot serve one stage, before any draw
#' @noRd
validate_frame_vars <- function(
  frame,
  stage_spec,
  allow_empty = FALSE,
  parent_cluster_vars = character(0),
  call = rlang::caller_env()
) {
  if (nrow(frame) == 0 && !allow_empty) {
    abort_samplyr(
      "Frame has 0 rows",
      call = call,
      class = "samplyr_error_frame_empty"
    )
  }

  missing <- setdiff(stage_required_vars(stage_spec), names(frame))
  if (length(missing) > 0) {
    abort_samplyr(
      c(
        "Required {cli::qty(length(missing))} variable{?s} not found in frame:",
        "x" = "{.val {missing}}"
      ),
      call = call,
      class = "samplyr_error_frame_missing_vars"
    )
  }

  roles <- frame_var_roles(stage_spec)
  abort_frame_var(frame, roles$strata, "na", call = call)
  abort_frame_var(frame, roles$cluster, "na", call = call)
  abort_frame_var(frame, roles$strata, "key", call = call)
  abort_frame_var(frame, roles$cluster, "key", call = call)
  # A stratum taken whole reads no size, so a missing one is allowed there.
  whole <- size_free_rows(frame, stage_spec)
  abort_frame_var(frame[!whole, , drop = FALSE], roles$mos, call = call)
  if (any(whole)) {
    abort_frame_var(
      frame[whole, , drop = FALSE],
      roles$mos,
      setdiff(roles$mos$checks, "na"),
      call = call
    )
  }
  warn_mos_zero(
    frame[!whole, , drop = FALSE],
    roles$mos$vars,
    stage_spec$clusters$vars,
    parent_cluster_vars
  )
  abort_frame_var(frame, roles$prn, call = call)
  abort_frame_var(frame, roles$aux, call = call)
  abort_frame_var(frame, roles$bounds, call = call)
  abort_frame_var(frame, roles$spread, call = call)
  invisible(TRUE)
}

#' Warn that units with a zero measure of size can never be selected
#'
#' Reads the rows of the strata drawn by size, one per cluster at a cluster
#' stage. A cluster is known by its parents' clusters as well as its own
#' columns, since a lower stage's ids can repeat across parents. An
#' all-zero measure is left to the PPS selection error.
#' @noRd
warn_mos_zero <- function(
  frame,
  mos_var,
  cluster_vars = NULL,
  parent_cluster_vars = character(0)
) {
  if (is_null(mos_var) || nrow(frame) == 0L) {
    return(invisible(NULL))
  }
  if (length(cluster_vars)) {
    key <- unique(c(intersect(parent_cluster_vars, names(frame)), cluster_vars))
    frame <- frame[!duplicated(frame[key]), , drop = FALSE]
  }
  mos_vals <- frame[[mos_var]]
  if (any(mos_vals == 0) && sum(mos_vals) > 0) {
    n_zero <- sum(mos_vals == 0)
    warn_samplyr(
      c(
        "MOS variable {.var {mos_var}} contains {n_zero} zero value{?s} in
         strata drawn by size.",
        "i" = "Units with MOS = 0 have zero inclusion probability and will
               never be selected.",
        "i" = "Consider removing them from the frame or assigning a positive measure of size."
      ),
      class = "samplyr_warning_mos_zero"
    )
  }
  invisible(NULL)
}

#' Capitalize the first letter of a message template
#' @noRd
upper_first <- function(x) {
  paste0(toupper(substr(x, 1L, 1L)), substr(x, 2L, nchar(x)))
}
