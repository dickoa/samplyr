#' The fingerprints a design file recorded, always as a list
#'
#' One frame is stored under `fingerprint`, several under `fingerprints`.
#' Reading either with `$` is a trap: the singular name is a prefix of the
#' plural one, so a file that recorded several answers a request for one with
#' all of them, and the comparison then reports every column of the first
#' frame as new. Extraction is exact, and callers see one shape.
#'
#' @return A list of fingerprints, or `NULL` when the file recorded none.
#' @noRd
recorded_fingerprints <- function(frame_info) {
  if (is_null(frame_info)) {
    return(NULL)
  }
  plural <- frame_info[["fingerprints"]]
  if (!is_null(plural)) {
    return(plural)
  }
  singular <- frame_info[["fingerprint"]]
  if (!is_null(singular)) {
    return(list(singular))
  }
  NULL
}

#' Compare supplied frames against what a design file recorded
#'
#' The single comparator for validation and replay. A count that does not
#' match is itself the difference: a file that records three registers gives
#' no information on one frame, and skipping the comparison without a message
#' would let a replay accept a sample that was never checked.
#'
#' @return Character vector of differences. It is empty when everything
#'   matches.
#' @noRd
fingerprint_diffs <- function(frame_info, frames) {
  recorded <- recorded_fingerprints(frame_info)
  if (is_null(recorded)) {
    return(character(0))
  }
  if (length(recorded) != length(frames)) {
    return(cli::format_inline(
      "{length(frames)} frame{?s} supplied; {length(recorded)} recorded"
    ))
  }

  diffs <- character(0)
  for (i in seq_along(frames)) {
    one <- fingerprint_differences(recorded[[i]], frames[[i]])
    if (length(one) == 0) {
      next
    }
    # No position label is used for a single frame.
    diffs <- c(
      diffs,
      if (length(recorded) == 1L) {
        one
      } else {
        paste0(frame_token(i, recorded[[i]][["name"]]), ": ", one)
      }
    )
  }
  diffs
}

#' Portable structural fingerprint. Content hashes and native column classes
#' are kept in the tool namespace because their canonicalization depends on
#' the implementation.
#' @noRd
portable_frame_fingerprint <- function(frame) {
  fingerprint <- list()
  fingerprint$row_count <- nrow(frame)
  fingerprint$column_count <- ncol(frame)
  fingerprint$columns <- lapply(names(frame), function(col) {
    list(name = col, type = portable_column_type(frame[[col]]))
  })
  fingerprint
}

#' @noRd
portable_column_type <- function(x) {
  if (inherits(x, "POSIXt")) {
    return("date_time")
  }
  if (inherits(x, "Date")) {
    return("date")
  }
  if (inherits(x, "difftime")) {
    return("duration")
  }
  if (is.ordered(x)) {
    return("ordered_categorical")
  }
  if (is.factor(x)) {
    return("categorical")
  }
  if (is.logical(x)) {
    return("boolean")
  }
  if (is.integer(x)) {
    return("integer")
  }
  if (is.numeric(x)) {
    return("number")
  }
  if (is.character(x)) {
    return("string")
  }
  if (is.raw(x)) {
    return("binary")
  }
  if (is.list(x)) {
    return("composite")
  }
  "tool_specific"
}

#' @noRd
samplyr_frame_fingerprint <- function(frame, frame_label) {
  out <- list()
  if (!is_null(frame_label) && !is.na(frame_label)) {
    out$source <- list(kind = "r_expression", value = frame_label)
  }
  out$columns <- lapply(names(frame), function(col) {
    list(name = col, class = I(class(frame[[col]])))
  })
  out$hash <- list(
    algorithm = "rlang::hash",
    value = frame_content_hash(frame)
  )
  out
}

#' Content hash of a frame for fingerprinting
#'
#' Hashes a plain named list of the frame's columns, sorted by name in
#' radix (locale-independent) order. Designs execute by column name, so
#' the data-frame wrapper (tibble vs data.frame class, row names,
#' grouping) and the column order must not contribute: frames differing
#' only in those respects are the same population. Row order does
#' contribute, because replaying a seed against reordered rows selects
#' different units.
#'
#' `columns` restricts the hash to a subset of columns. The frame
#' digest has this for the role-scoped fingerprint, which must not be
#' invalidated by analysis columns added later.
#' @noRd
frame_content_hash <- function(frame, columns = NULL) {
  nms <- names(frame)
  if (!is_null(columns)) {
    nms <- intersect(nms, columns)
  }
  ord <- nms[order(nms, method = "radix")]
  cols <- lapply(ord, function(nm) hash_ready(frame[[nm]]))
  names(cols) <- ord
  rlang::hash(cols)
}

#' Describe how a frame differs from a stored fingerprint
#' @noRd
fingerprint_differences <- function(fp, frame) {
  has_content_hash <- !is_null(fp$hash)
  if (has_content_hash && identical(fp$hash, frame_content_hash(frame))) {
    return(character(0))
  }

  diffs <- character(0)

  fp_nrow <- fp$nrow
  if (!is_null(fp_nrow) && fp_nrow != nrow(frame)) {
    diffs <- c(
      diffs,
      cli::format_inline(
        "{nrow(frame)} row{?s} instead of the {fp_nrow} recorded"
      )
    )
  }

  recorded_names <- vapply(
    fp$columns,
    function(col) as.character(col$name),
    character(1)
  )
  recorded_types <- vapply(
    fp$columns,
    function(col) as.character(col$type),
    character(1)
  )

  removed <- setdiff(recorded_names, names(frame))
  if (length(removed) > 0) {
    diffs <- c(
      diffs,
      cli::format_inline(
        "recorded column{?s} {.val {removed}} no longer present"
      )
    )
  }

  added <- setdiff(names(frame), recorded_names)
  if (length(added) > 0) {
    diffs <- c(
      diffs,
      cli::format_inline("new column{?s} {.val {added}}")
    )
  }

  common <- intersect(recorded_names, names(frame))
  current_types <- vapply(
    frame[common],
    function(x) class(x)[[1]],
    character(1)
  )
  previous_types <- recorded_types[match(common, recorded_names)]
  changed <- common[current_types != previous_types]
  if (length(changed) > 0) {
    details <- paste0(
      changed,
      " (",
      current_types[match(changed, common)],
      " instead of ",
      previous_types[match(changed, common)],
      ")"
    )
    diffs <- c(
      diffs,
      cli::format_inline("column type{?s} changed: {details}")
    )
  }

  if (length(diffs) == 0 && has_content_hash) {
    diffs <- "same structure but different content (hash mismatch)"
  }
  diffs
}
