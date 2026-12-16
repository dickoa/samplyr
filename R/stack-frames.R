## Overlapping frames covering one target population

# These independently sampled frames overlap on one target population.

#' The separator between frame names in a domain label
#'
#' A frame name that contains it is rejected, so the label can be split
#' back into frame names.
#' @noRd
frame_domain_separator <- "+"

#' @noRd
frame_stack_columns <- c(".frame", ".domain")

#' Stack samples selected from overlapping frames
#'
#' @description
#' `stack_frames()` combines two or more samples, each selected from a frame
#' that covers part of one target population, into one object that records
#' the frames to which each sampled unit belongs. For example, frame A and
#' frame B are two registers of the same people, and a person listed in both
#' is eligible for selection in both frames.
#'
#' The samples are selected independently, with two designs, two frames, two
#' seeds and two calls to [execute()]. They are combined only by
#' `stack_frames()`.
#'
#' @details
#' # Membership
#'
#' `membership` gives, for each frame, the column that indicates whether a
#' unit belongs to the frame. Every component must contain all of these
#' columns, not only its own. A unit selected from frame A must have a value
#' for frame B, because the estimators of multiple frames use it. A missing
#' membership is an error.
#'
#' Membership columns must be logical. Integer 0 and 1 are rejected, because
#' numeric overlap information is a different input, on a different scale.
#'
#' # Independence of the frames
#'
#' The variance of an additive estimator computed from a stack is the sum of
#' the variances of the weighted contributions of its components, which
#' holds only when the frames were sampled independently. Two checks
#' detect a violation, and neither establishes independence.
#'
#' Two components with the same recorded seed give a warning. A component
#' executed with `seed = NULL` records no seed and is not checked, so a
#' census executed without a seed gives no warning.
#'
#' Two components drawn on the same permanent random numbers are dependent
#' samples, regardless of their seeds. `stack_frames()` compares the
#' PRN values recorded at execution, the PRN column of a stage whose values
#' are not recorded, and the registers given with [exante_overlaps()]. A
#' register verified as the frame used by [execute()] gives exact values for
#' every unit of the frame, including the units it did not select. The
#' components are treated as dependent when a recorded value of one equals,
#' with more than six decimals, a recorded value of the other or a value of
#' its verified register, when more than half of the units selected in both
#' have equal values, or when the two verified registers have such equal
#' values, even with no selected unit in common. The weights and point
#' estimates are unchanged, and [`as_svydesign()`][as_svydesign.frame_stack]
#' and [`as_svrepdesign()`][as_svrepdesign.frame_stack] stop with an error on
#' the stack.
#'
#' Other equal values give a warning at export. This includes a value in a
#' register that was not verified, a value in a PRN column that can have
#' been edited after the draw, and a value with six decimals or fewer for a
#' minority of the units. Independent PRNs rounded to a few decimal places
#' can coincide, so after a warning, check how the PRNs were generated.
#' Store PRNs shared across frames at full precision, so that the check
#' detects them.
#'
#' Distinct seeds and distinct PRN columns do not show independence. A PRN
#' updated as `1 - prn`, for example, makes two frames dependent without a
#' common value. A stack of dependent frames requires a variance estimator
#' that includes the covariance between them, which these exports do not
#' compute.
#'
#' # Weights and coverage
#'
#' `stack_frames()` does not combine the weights, and the components keep
#' their design weights. The choice of an estimator, such as Hartley's
#' estimator, the multiplicity estimator (Mecatti 2007) or the
#' pseudo-maximum-likelihood estimator, depends on the estimand and on the
#' design effects (Lohr 2021), so it is made at estimation.
#'
#' `stack_frames()` does not check that the frames together cover the target
#' population. This is an assumption about the registers. The estimates
#' cover the units with a positive probability of selection in at least one
#' frame, and a study variable must measure the same quantity regardless of
#' the frame from which the unit was selected. With [exante_overlaps()], the
#' printed stack gives the number of units of the registers whose
#' probabilities sum to zero over the frames, which no estimate covers.
#'
#' @param ... Two or more named samples, one per frame, each an executed
#'   `tbl_sample`. The names are the frame names, used in the `.domain`
#'   labels, so a name must not contain `+`.
#' @param membership A named character vector that maps each frame name to
#'   the column of its membership indicator, as `c(frame_name =
#'   "column_name")`. Every component must contain every one of the columns.
#'   A unit selected in more than one component, matched by `key`, must have
#'   the same membership in each, or the stack is rejected. The membership of
#'   a unit selected in one component only is used as given.
#' @param key The column that identifies the unit of the target population,
#'   present in every component, bare or as `.data[[v]]`, or several columns
#'   with `c()` that together identify it, such as `c(region, ea_id)`. The
#'   same unit can be selected from several frames, so the key can repeat
#'   across components. Within a component, it must be unique, or unique per
#'   selection for a component drawn with replacement.
#' @param overlaps Optional. The probability, or the weight, that each
#'   sampled unit would have had in every frame, including the frames from
#'   which it was not selected. Name the columns that contain them with
#'   [declared_overlaps()], which states the scale, since the scale is never
#'   inferred from the values. Or name the registers with [exante_overlaps()]
#'   to compute the probabilities from the design of each component, exact
#'   by default (approximate values require `allow_approximate = TRUE`) and
#'   checked against the execution. For a frame drawn with replacement or
#'   with minimum replacement, the value is the expected number of hits of
#'   the unit in that frame, or its reciprocal on the weight scale, and it
#'   can exceed one. For a partial sample, the value is that of the stages
#'   executed. Required by `estimator = "expected"` at export, and not used
#'   by the default estimator, which uses membership only.
#'
#' @return An object of class `frame_stack`: a named list of the component
#'   samples, unchanged, with the membership mapping, the key and the
#'   overlap record, if any. It is neither a `tbl_sample` nor a data frame.
#'   `[[` returns a component, and
#'   [`as.data.frame()`][as.data.frame.frame_stack] returns the rows of all
#'   components bound together.
#'
#' @references
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' Mecatti, F. (2007). A single frame multiplicity estimator for multiple
#' frame surveys. *Survey Methodology*, 33(2), 151-157.
#'
#' @examples
#' population <- data.frame(
#'   person_id = 1:60,
#'   in_landline = rep(c(TRUE, FALSE), times = c(40, 20)),
#'   in_cell = rep(c(FALSE, TRUE), times = c(10, 50))
#' )
#'
#' s_landline <- sampling_design() |>
#'   draw(n = 10) |>
#'   execute(population[population$in_landline, ], seed = 1)
#'
#' s_cell <- sampling_design() |>
#'   draw(n = 12) |>
#'   execute(population[population$in_cell, ], seed = 2)
#'
#' frames <- stack_frames(
#'   landline = s_landline,
#'   cell = s_cell,
#'   membership = c(landline = "in_landline", cell = "in_cell"),
#'   key = person_id
#' )
#'
#' frames
#' summary(frames)
#' head(as.data.frame(frames))
#'
#' @seealso [as.data.frame.frame_stack()] for the rows of all components,
#'   [share_weights()] for reaching a linked population through one frame
#'
#' @family multiple frames
#' @export
stack_frames <- function(..., membership, key, overlaps = NULL) {
  samples <- rlang::list2(...)
  check_frame_components(samples)

  if (missing(membership)) {
    abort_samplyr(
      c(
        "{.arg membership} must be given.",
        "i" = "Map every frame name to the column of its membership
               indicator: {.code membership = c(frame = \"column\")}.",
        "i" = "The membership columns give the frames to which each sampled
               unit belongs, and samplyr does not infer a column from a frame
               name."
      ),
      class = "samplyr_error_stack_frames_membership"
    )
  }
  membership <- parse_membership_map(membership, names(samples))
  key_col <- parse_frame_key(rlang::enquo(key))
  overlap_spec <- parse_overlap_spec(overlaps, names(samples))

  validate_frame_stack(samples, membership, key_col, overlap_spec)
  overlap_spec <- resolve_frame_overlaps(
    samples,
    membership,
    overlap_spec,
    key = key_col
  )
  prn_registers <- attr(overlap_spec, "prn_registers")
  attr(overlap_spec, "prn_registers") <- NULL
  warn_reused_frame_seeds(samples)
  coupled <- stack_prn_coupling(samples, key_col, prn_registers)
  tied <- attr(coupled, "tied")
  attributes(coupled) <- NULL

  stack <- new_frame_stack(
    samples,
    membership = membership,
    key = key_col,
    overlaps = overlap_spec
  )
  attr(stack, "prn_coupled") <- coupled
  attr(stack, "prn_tied") <- tied
  stack
}

#' Pairs of components drawn on the same permanent random numbers
#'
#' PRNs are continuous uniforms, so two components with the same value for
#' a unit were drawn on one copy. The values are those recorded at
#' execution, and those of the PRN column where no record contains them.
#' Rows outside certainty are matched on the key. With registers given to
#' `exante_overlaps()`, the register PRNs of the units each component drew
#' on, from `register_stage_prns()`, are compared as well, which reaches
#' units selected from one frame only. The PRNs of a register other than
#' the frame used by execute() are not verified, so its ties only give a
#' warning. The PRNs recorded for one frame are also compared with the exact
#' register of the other frame, where a full-precision tie couples the pair
#' even when the first register is not exact. That comparison often
#' contains a single unit, so no majority rule is applied.
#' A PRN column read where no record exists can have been edited after the
#' draw. When the frame's register is exact, its values replace the
#' column's. Otherwise one full-precision tie on a column value only warns,
#' and the majority rule still couples, since one edit cannot make most of
#' the common units tie.
#' @param registers NULL, or a list of `prns`, the `register_stage_prns()`
#'   results named by component, and `exact`, a named logical marking the
#'   registers that are the frame their component was drawn from.
#' @return A character vector of the coupled pairs, such as `"a and b"`,
#'   with the attribute `tied` naming the pairs that share a coarse PRN for
#'   some of their common units but not most, as `"a and b (1 of 5 units)"`.
#' @noRd
stack_prn_coupling <- function(samples, key, registers = NULL) {
  exact <- registers$exact
  sources <- lapply(
    stats::setNames(names(samples), names(samples)),
    function(nm) {
      src <- sample_stage_prns(samples[[nm]], key)
      if (isTRUE(exact[[nm]])) {
        src <- prns_from_exact_register(src, registers$prns[[nm]], key)
      }
      src
    }
  )
  union_of <- function(src) {
    found <- Filter(Negate(is_null), src)
    if (length(found) > 0L) vctrs::vec_unique(vctrs::vec_rbind(!!!found))
  }
  prn_values <- lapply(sources, union_of)
  nms <- names(samples)
  fine <- function(n) n[["fine"]] > 0L
  most <- function(n) 2L * n[["tied"]] > n[["common"]]
  # Frame `from`'s own PRNs against the exact register of frame `to`.
  against_register <- function(from, to) {
    if (!isTRUE(exact[[to]])) {
      return(list())
    }
    to_prns <- registers$prns[[to]]
    list(
      recorded = prn_shared_counts(sources[[from]]$recorded, to_prns),
      column = prn_shared_counts(sources[[from]]$column, to_prns)
    )
  }
  coupled <- character(0)
  tied <- character(0)
  for (i in seq_along(nms)) {
    for (j in seq_along(nms)) {
      if (j <= i) {
        next
      }
      recorded <- prn_shared_counts(
        sources[[i]]$recorded,
        sources[[j]]$recorded
      )
      drawn <- prn_shared_counts(prn_values[[i]], prn_values[[j]])
      listed <- prn_shared_counts(registers$prns[[i]], registers$prns[[j]])
      mixed <- c(against_register(i, j), against_register(j, i))
      counts <- c(list(drawn, listed), mixed)
      pair <- paste(nms[[i]], "and", nms[[j]])
      if (
        fine(recorded) ||
          most(drawn) ||
          (isTRUE(exact[[i]]) &&
            isTRUE(exact[[j]]) &&
            (fine(listed) || most(listed))) ||
          any(vapply(mixed[names(mixed) == "recorded"], fine, NA))
      ) {
        coupled <- c(coupled, pair)
      } else if (any(vapply(counts, function(n) n[["tied"]] > 0L, NA))) {
        tied <- c(tied, prn_tie_phrase(pair, counts))
      }
    }
  }
  structure(coupled, tied = tied)
}

#' Read a frame's column PRNs from its exact register instead
#'
#' The frame used by execute() contains the values read in the draw, which
#' an edit of the PRN column of the sample after the draw does not change.
#' A unit that the register shows as not randomly selected is dropped.
#' @param src A `sample_stage_prns()` result.
#' @param register The frame's `register_stage_prns()` result.
#' @noRd
prns_from_exact_register <- function(src, register, key) {
  if (is_null(src$column)) {
    return(src)
  }
  drawn <- if (!is_null(register)) {
    register[vctrs::vec_in(register[key], src$column[key]), , drop = FALSE]
  }
  found <- Filter(Negate(is_null), list(src$recorded, drawn))
  list(
    recorded = if (length(found) > 0L) {
      vctrs::vec_unique(vctrs::vec_rbind(!!!found))
    },
    column = NULL
  )
}

#' The PRNs a sample's rows were drawn on, by where they were read
#'
#' Rows selected with certainty at a stage are excluded for that stage.
#' @return A list of `recorded`, the values from the record of the sample,
#'   and `column`, those read from the PRN column of a stage the record does
#'   not contain. Each is a data frame of the key columns and `.prn`, or NULL.
#' @noRd
sample_stage_prns <- function(sample, key) {
  design <- get_design(sample)
  rows <- as.data.frame(sample)
  record <- sample_prn_record(sample)
  out <- list(recorded = list(), column = list())
  for (k in get_stages_executed(sample)) {
    prn <- design$stages[[k]]$draw_spec$prn
    if (is_null(prn)) {
      next
    }
    value <- recorded_prn_values(record, k, rows)
    source <- "recorded"
    drawn <- !is.na(value)
    if (is_null(value)) {
      if (!is.numeric(rows[[prn]])) {
        next
      }
      value <- rows[[prn]]
      source <- "column"
      drawn <- !executed_certainty(design, k, rows)
    }
    out[[source]] <- c(
      out[[source]],
      list(vctrs::new_data_frame(c(
        .subset(vctrs::vec_slice(rows, drawn), key),
        list(.prn = value[drawn])
      )))
    )
  }
  lapply(out, function(parts) {
    if (length(parts) > 0L) vctrs::vec_unique(vctrs::vec_rbind(!!!parts))
  })
}

#' For a pair of frames, report the ties from the source with the most units
#' in common among the sources with ties
#' @param counts A list of `prn_shared_counts()` results, one per source.
#' @noRd
prn_tie_phrase <- function(pair, counts) {
  counts <- Filter(function(n) n[["tied"]] > 0L, counts)
  n <- counts[[which.max(vapply(counts, `[[`, 0L, "common"))]]
  sprintf("%s (%d of %d units)", pair, n[["tied"]], n[["common"]])
}

#' How many units two frames have in common, and how many have the same PRN
#'
#' Frames drawn on the same PRNs share them for nearly every unit they have
#' in common, which couples them. A tie on a value with more than six
#' decimals cannot come from independent PRNs, so it couples them too.
#' Independent PRNs stored with few decimals can tie for a unit at random,
#' so a minority of such ties gives a warning.
#' @param a,b Data frames of the key columns and `.prn`, or NULL.
#' @return Integers `common`, `tied` and `fine`, the tied units whose value
#'   has more than six decimals.
#' @noRd
prn_shared_counts <- function(a, b) {
  if (NROW(a) == 0L || NROW(b) == 0L) {
    return(c(common = 0L, tied = 0L, fine = 0L))
  }
  key <- setdiff(names(a), ".prn")
  units <- vctrs::vec_unique(a[key])
  ties <- a[vctrs::vec_in(a, b), , drop = FALSE]
  scaled <- ties$.prn * 1e6
  fine <- !is.na(scaled) & abs(scaled - round(scaled)) > 1e-6
  c(
    common = sum(vctrs::vec_in(units, b[key])),
    tied = NROW(vctrs::vec_unique(ties[key])),
    fine = NROW(vctrs::vec_unique(ties[fine, key, drop = FALSE]))
  )
}

#' The PRN each row was selected on at a stage, from the sample's record
#'
#' The record keeps the values the draw used, so an edit of the PRN column
#' afterwards does not change them. `NA` marks a row selected with
#' certainty at the stage, and `NULL` a stage the record does not contain.
#' @noRd
recorded_prn_values <- function(record, stage_idx, rows) {
  entry <- Find(function(e) isTRUE(e$stage == stage_idx), record)
  if (is_null(entry) || !all(entry$key %in% names(rows))) {
    return(NULL)
  }
  at <- vctrs::vec_match(
    vctrs::new_data_frame(.subset(rows, entry$key)),
    entry$table[entry$key]
  )
  entry$table[[entry$value]][at]
}

#' Stop with an error for the variance of a stack whose frames share PRNs
#' @noRd
check_stack_prn_coupling <- function(x, fn_name, call = caller_env()) {
  coupled <- attr(x, "prn_coupled")
  tied <- attr(x, "prn_tied")
  if (length(coupled) == 0L && length(tied) > 0L) {
    warn_samplyr(
      c(
        "Frames {tied} have equal permanent random numbers for some units.",
        "i" = "If these units were selected on common numbers, their
               selections in the frames are dependent, and the variance of the
               stack, the sum of the variances of the frames, omits their
               covariance. This covariance can be large for a unit with a large
               value.",
        "i" = "Independent PRNs rounded to a few decimal places can also
               coincide. Check how the PRNs were generated, and to estimate
               the variance of the stack, draw each frame on separate permanent
               random numbers."
      ),
      class = "samplyr_warning_frame_stack_prn_shared",
      call = call
    )
    return(invisible(NULL))
  }
  if (length(coupled) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn_name}} requires the frames of the stack to be sampled
       independently.",
      "x" = "Frames {coupled} have the same permanent random numbers for a
             unit, so their selections are dependent, and the sum of their
             variances omits the covariance.",
      "i" = "The weights and point estimates are unchanged. To estimate the
             variance, draw each frame on separate permanent random numbers."
    ),
    class = "samplyr_error_frame_stack_coupled",
    call = call
  )
}

#' Declare the overlap columns and their scale
#'
#' @description
#' `declared_overlaps()` specifies the `overlaps` argument of [stack_frames()]
#' by naming, for each frame, the column that contains the inclusion
#' probability of each sampled unit in that frame, or its weight. The value
#' is required for every frame, including the frames from which the unit was
#' not selected. `scale` states whether the columns contain probabilities
#' or weights.
#'
#' To compute the values from the frame registers instead, use
#' [exante_overlaps()].
#'
#' @details
#' The scale is declared and not inferred from the values.
#' `survey::multiframe()` infers it, and reads the values as weights when,
#' for one of the samples, no non-zero value in any frame is below 1.
#' `stack_frames()` converts weights to probabilities, so the two scales give
#' the same result. `scale` has no default, because a probability of 1 and a
#' weight of 1 are the same number.
#'
#' A probability is between 0 and 1, and a weight is at least 1. For a frame
#' drawn with replacement or with minimum replacement, the column contains
#' the expected number of hits of the unit in that frame on the
#' `"probabilities"` scale, and its inverse on the `"weights"` scale. The
#' expected number of hits can exceed 1, and its inverse can be below 1. The
#' bound of the column of a frame depends on the stages executed by the
#' component of that frame, and applies in every component that contains the
#' column. For a partial sample whose stages with replacement are not
#' executed yet, the probabilities of the members of the frame are at most 1
#' and their weights are at least 1.
#'
#' A member of a frame with inclusion probability 0 in that frame, such as a
#' unit of size zero, has `0` on the `"probabilities"` scale and `Inf` on the
#' `"weights"` scale. Any other weight of a member must be positive and have a
#' finite inverse. A unit outside a frame has `0` or `NA` in the column of that
#' frame, on either scale. On the probability scale, the values of a unit
#' must sum to a positive, finite number over the frames.
#'
#' For a unit selected from a frame, the value in that frame must equal
#' `1 / .weight` on the `"probabilities"` scale and `.weight` on the
#' `"weights"` scale, so it is positive and finite.
#' All rows of a unit must have the same value for a given frame, in each
#' component that selected the unit and in each of its hits, whether or not
#' the unit was selected from that frame.
#'
#' @param ... One named argument per frame, with the frame name and the
#'   column name as a string:
#'   `declared_overlaps(area = "pi_area", list = "pi_list", scale = ...)`.
#' @param scale The quantity that the columns contain, `"probabilities"` or
#'   `"weights"`. It must be given by name.
#'
#' @return An object of class `samplyr_overlap_spec`, with the scale and the
#'   columns, passed as `overlaps` to [stack_frames()].
#'
#' @seealso [exante_overlaps()] to compute the values from the registers
#'
#' @examples
#' ## Two registers of one population, with the probabilities as columns
#' # Persons 1 to 40 are in register a, persons 21 to 60 in register b.
#' population <- data.frame(id = 1:60, in_a = 1:60 <= 40, in_b = 1:60 > 20)
#' population$pi_a <- ifelse(population$in_a, 10 / 40, 0)
#' population$pi_b <- ifelse(population$in_b, 20 / 40, 0)
#' population$w_a <- ifelse(population$in_a, 1 / population$pi_a, 0)
#' population$w_b <- ifelse(population$in_b, 1 / population$pi_b, 0)
#'
#' a <- sampling_design() |>
#'   draw(n = 10) |>
#'   execute(population[population$in_a, ], seed = 1)
#' b <- sampling_design() |>
#'   draw(n = 20) |>
#'   execute(population[population$in_b, ], seed = 2)
#'
#' stack_frames(
#'   a = a,
#'   b = b,
#'   membership = c(a = "in_a", b = "in_b"),
#'   key = id,
#'   overlaps = declared_overlaps(
#'     a = "pi_a",
#'     b = "pi_b",
#'     scale = "probabilities"
#'   )
#' )
#'
#' ## The same values as weights
#' stack_frames(
#'   a = a,
#'   b = b,
#'   membership = c(a = "in_a", b = "in_b"),
#'   key = id,
#'   overlaps = declared_overlaps(a = "w_a", b = "w_b", scale = "weights")
#' )
#'
#' @family multiple frames
#' @export
declared_overlaps <- function(..., scale) {
  if (missing(scale)) {
    abort_samplyr(
      c(
        "{.arg scale} must be given.",
        "i" = "Give {.val probabilities} or {.val weights} as the scale of the
               columns.",
        "i" = "{.fn declared_overlaps} does not infer the scale from the
               values, because a probability of 1 and a weight of 1 are the
               same number."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  if (!is_scalar_string(scale) || !scale %in% overlap_scales) {
    abort_samplyr(
      c(
        "{.arg scale} must be {.val probabilities} or {.val weights}.",
        "x" = "Got {.code {as_label(scale)}}."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  new_overlap_spec(scale, rlang::list2(...))
}

#' @noRd
overlap_scales <- c("probabilities", "weights")

#' @noRd
is_overlap_spec <- function(x) {
  inherits(x, "samplyr_overlap_spec")
}

#' A stack of frames is a collection, not a sample
#'
#' The components are separately weighted samples of overlapping registers.
#' Binding their rows with the design weights would estimate the overlap
#' domain once from each frame. The object therefore stores each component
#' separately with its execution receipt, and the overlap is treated at
#' estimation.
#' @noRd
new_frame_stack <- function(samples, membership, key, overlaps = NULL) {
  structure(
    samples,
    membership = membership,
    key = key,
    overlaps = overlaps,
    class = "frame_stack"
  )
}

## Argument parsing

#' @noRd
parse_membership_map <- function(map, frames, call = caller_env()) {
  nms <- names(map)
  if (
    !is.character(map) ||
      length(map) == 0L ||
      is_null(nms) ||
      !all(nzchar(nms)) ||
      anyNA(map) ||
      anyNA(nms)
  ) {
    abort_samplyr(
      c(
        "{.arg membership} must be a named character vector.",
        "i" = "Name the frames as the components are named:
               {.code membership = c(frame = \"column\")}."
      ),
      class = "samplyr_error_stack_frames_membership",
      call = call
    )
  }

  extra <- setdiff(nms, frames)
  absent <- setdiff(frames, nms)
  if (length(extra) > 0 || length(absent) > 0 || anyDuplicated(nms) > 0) {
    abort_samplyr(
      c(
        "{.arg membership} must name every frame exactly once.",
        if (length(absent) > 0) {
          c("x" = "No entry for {.val {absent}}.")
        },
        if (length(extra) > 0) {
          c("x" = "No component named {.val {extra}}.")
        },
        if (anyDuplicated(nms) > 0) {
          c("x" = "Repeated: {.val {unique(nms[duplicated(nms)])}}.")
        }
      ),
      class = "samplyr_error_stack_frames_membership",
      call = call
    )
  }

  if (anyDuplicated(unname(map)) > 0) {
    abort_samplyr(
      c(
        "Each frame requires its own membership column.",
        "x" = "{.field {unique(map[duplicated(unname(map))])}} is given for
               more than one frame.",
        "i" = "With one column for two frames, every unit would belong to
               both."
      ),
      class = "samplyr_error_stack_frames_membership",
      call = call
    )
  }

  map[frames]
}

#' Match a declared overlap spec to the frames of the stack
#' @noRd
parse_overlap_spec <- function(overlaps, frames, call = caller_env()) {
  if (is_null(overlaps)) {
    return(NULL)
  }
  if (is_exante_overlap_spec(overlaps)) {
    return(overlaps)
  }
  # Accept an existing frame stack record.
  if (is_resolved_overlaps(overlaps)) {
    abort_samplyr(
      c(
        "{.arg overlaps} must be the request returned by
         {.fn exante_overlaps}, not a record computed by an earlier
         {.fn stack_frames} call.",
        "x" = "The record contains one probability per selected unit of the
               components for which it was computed.",
        "i" = "Pass the {.fn exante_overlaps} request again, so that the
               probabilities are computed for these components."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  if (!is_overlap_spec(overlaps)) {
    abort_samplyr(
      c(
        "{.arg overlaps} must come from {.fn declared_overlaps} or
         {.fn exante_overlaps}.",
        "i" = "The scale is declared and never inferred from the values,
               because a probability of one and a weight of one are the same
               number."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  nms <- names(overlaps$cols)
  if (!setequal(nms, frames)) {
    abort_samplyr(
      c(
        "{.arg overlaps} must name every frame exactly once.",
        "x" = "Frames: {.val {frames}}. Given: {.val {nms}}."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  overlaps$cols <- overlaps$cols[frames]
  overlaps
}

#' Read `key` as one bare column name
#'
#' `why` states what the caller uses the key for, shown when it is missing.
#' @noRd
parse_frame_key <- function(
  quo,
  class = "samplyr_error_stack_frames_key",
  why = c(
    "i" = "It identifies the target-population unit,
                                     so that the same unit selected from two
                                     frames is recognizable as one unit.",
    "i" = "Use a bare column present in every
                                     component, or {.code c()} of columns
                                     that together name a unit."
  ),
  call = caller_env()
) {
  if (rlang::quo_is_missing(quo)) {
    abort_samplyr(
      c("{.arg key} must be given.", why),
      class = class,
      call = call
    )
  }

  expr <- quo_get_expr(quo)
  # One column, or several with c() that together name a unit.
  parts <- if (is.call(expr) && identical(expr[[1L]], quote(c))) {
    as.list(expr)[-1L]
  } else {
    list(expr)
  }
  env <- rlang::quo_get_env(quo)
  key <- vapply(
    parts,
    function(part) column_term_name(part, env) %||% NA_character_,
    character(1)
  )
  if (length(parts) == 0L || anyNA(key) || !is_null(names(parts))) {
    abort_samplyr(
      c(
        "{.arg key} must be a column name, bare or {.code .data[[v]]}, or
         {.code c()} of them.",
        "x" = "Got {.code {as_label(expr)}}."
      ),
      class = class,
      call = call
    )
  }
  key <- unname(key)
  if (anyDuplicated(key) > 0L) {
    abort_samplyr(
      c(
        "{.arg key} must name each column once.",
        "x" = "{.field {unique(key[duplicated(key)])}} is named twice."
      ),
      class = class,
      call = call
    )
  }
  key
}

#' The key of a unit as a reader sees it, such as `region = N, ea_id = 3`
#' @noRd
key_value_labels <- function(keys) {
  if (ncol(keys) == 1L) {
    return(as.character(keys[[1L]]))
  }
  do.call(
    paste,
    c(
      lapply(names(keys), function(v) paste0(v, " = ", keys[[v]])),
      sep = ", "
    )
  )
}

## Structural checks

#' The components themselves, before anything is asked of their columns
#' @noRd
check_frame_components <- function(samples, call = caller_env()) {
  if (length(samples) < 2L) {
    abort_samplyr(
      c(
        "{.fn stack_frames} requires two or more samples.",
        "x" = "{length(samples)} {?was/were} given.",
        "i" = "Use a single sample directly, or export it with
               {.fn as_svydesign}."
      ),
      class = "samplyr_error_stack_frames_input",
      call = call
    )
  }

  nms <- names(samples) %||% rep("", length(samples))
  if (!all(nzchar(nms)) || anyNA(nms)) {
    abort_samplyr(
      c(
        "Every frame must be named.",
        "x" = "Argument{cli::qty(sum(!nzchar(nms) | is.na(nms)))}{?s}
               {which(!nzchar(nms) | is.na(nms))} {?has/have} no name.",
        "i" = "The argument name is the frame name, used in the domain labels:
               {.code stack_frames(area = s_area, list = s_list, ...)}."
      ),
      class = "samplyr_error_stack_frames_names",
      call = call
    )
  }
  if (anyDuplicated(nms) > 0) {
    abort_samplyr(
      c(
        "Frame names must be distinct.",
        "x" = "Repeated: {.val {unique(nms[duplicated(nms)])}}.",
        "i" = "Two frames with one name cannot be distinguished in a domain
               label."
      ),
      class = "samplyr_error_stack_frames_names",
      call = call
    )
  }
  collides <- grep(frame_domain_separator, nms, fixed = TRUE, value = TRUE)
  if (length(collides) > 0) {
    abort_samplyr(
      c(
        "Frame names must not contain {.val {frame_domain_separator}}.",
        "x" = "Offending: {.val {collides}}.",
        "i" = "The character separates the frame names in a {.field .domain}
               label, so a name that contains it makes the label ambiguous."
      ),
      class = "samplyr_error_stack_frames_separator",
      call = call
    )
  }

  bad <- which(!vapply(samples, is_tbl_sample, logical(1)))
  if (length(bad) > 0) {
    first <- nms[[bad[[1]]]]
    abort_samplyr(
      c(
        "Every component must be an executed sample.",
        "x" = "{cli::qty(length(bad))}Frame{?s} {.val {nms[bad]}}
               {cli::qty(length(bad))}{?is/are} not one.",
        frame_component_hint(first)
      ),
      class = "samplyr_error_stack_frames_input",
      call = call
    )
  }

  for (nm in nms) {
    check_single_replicate(samples[[nm]], "stack_frames", call = call)
    check_sample_unmodified(samples[[nm]], "stack_frames", call = call)
    check_reserve_settled(
      samples[[nm]],
      "stack_frames",
      action = "stack",
      call = call
    )
    check_no_dispositions(samples[[nm]], "stack_frames", "stack", call = call)
  }
  invisible(NULL)
}

#' The error for a component that is not a sample
#'
#' `membership` and `key` follow `...`, so they are matched by exact name and
#' a near miss lands among the components instead of raising R's own "unused
#' argument" error. It is diagnosed here, where the name is still visible.
#' @noRd
frame_component_hint <- function(name) {
  suggestion <- suggest_reserved_arg(
    name,
    c("membership", "key", "overlaps")
  )
  if (is_null(suggestion)) {
    c("i" = "Each comes from {.code execute(design, frame)}.")
  } else {
    c("i" = cli::format_inline("Did you mean {.arg {suggestion}}?"))
  }
}

#' Everything the components have to agree on, one question at a time
#'
#' Each check runs across all components rather than component by component,
#' so a message names every frame with the same problem instead of the first.
#' @noRd
validate_frame_stack <- function(
  samples,
  membership,
  key,
  overlaps = NULL,
  call = caller_env()
) {
  frames <- names(samples)
  cols <- unname(membership)

  clash <- unique(unlist(
    lapply(samples, function(s) {
      intersect(names(s), frame_stack_columns)
    }),
    use.names = FALSE
  ))
  if (length(clash) > 0) {
    abort_samplyr(
      c(
        "{.fn stack_frames} generates columns that a component already
         contains as data.",
        "x" = "Conflicting: {.field {clash}}.",
        "i" = "The generated names are {.field {frame_stack_columns}}. Rename
               the data columns before stacking."
      ),
      class = "samplyr_error_stack_frames_columns",
      call = call
    )
  }

  for (col in cols) {
    without <- frames[
      !vapply(samples, function(s) col %in% names(s), logical(1))
    ]
    if (length(without) > 0) {
      abort_samplyr(
        c(
          "Every component must contain every membership column.",
          "x" = "{.field {col}} is missing from {.val {without}}.",
          "i" = "A unit selected from one frame requires a membership value
                 for each other frame, which the estimators of multiple frames
                 use."
        ),
        class = "samplyr_error_stack_frames_membership",
        call = call
      )
    }
  }

  check_membership_type(samples, cols, call = call)
  check_membership_complete(samples, membership, call = call)
  check_frame_key_columns(samples, key, call = call)
  check_membership_consistent(samples, membership, key, call = call)
  check_frame_overlaps(samples, membership, overlaps, key = key, call = call)
  invisible(NULL)
}

#' Everything a declared overlap has to satisfy before it is stored
#'
#' The values are the inclusion probabilities or expected hits of a unit in
#' frames it may not have been selected from, so only the diagonal can be
#' checked against the realized sample. The design weight of the sample is
#' recorded, so a supplied own-frame value that differs from it stops with
#' an error here instead of giving a wrong variance.
#' @noRd
check_frame_overlaps <- function(
  samples,
  membership,
  overlaps,
  key,
  call = caller_env()
) {
  if (is_null(overlaps)) {
    return(NULL)
  }
  frames <- names(samples)

  shared <- frames[vapply(
    samples,
    function(component) {
      identical(sample_weight_contract(component), "shared")
    },
    logical(1)
  )]
  if (length(shared) > 0) {
    abort_samplyr(
      c(
        "{.arg overlaps} cannot describe a component whose weights were
         shared from another population.",
        "x" = "{cli::qty(length(shared))}Frame{?s} {.val {shared}}
               {?has/have} shared weights.",
        "i" = "A shared weight is an estimation weight, not an inverse
               inclusion probability, so it cannot be used as the value of a
               unit in this frame.",
        "i" = "The probability that a target unit is reached depends on the
               joint inclusion of its linked source units, and samplyr does
               not compute it."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  # Defer register checks to overlap resolution.
  if (is_exante_overlap_spec(overlaps)) {
    return(invisible(NULL))
  }

  cols <- overlaps$cols
  for (col in cols) {
    without <- frames[
      !vapply(samples, function(s) col %in% names(s), logical(1))
    ]
    if (length(without) > 0) {
      abort_samplyr(
        c(
          "Every component must contain every overlap column.",
          "x" = "{.field {col}} is missing from {.val {without}}.",
          "i" = "The expected estimator requires the probability of a unit in
                 the frames from which it was not selected, so every component
                 must contain all the overlap columns."
        ),
        class = "samplyr_error_stack_frames_overlaps",
        call = call
      )
    }
  }

  # The bound of a column follows the stages the frame it describes ran.
  multi_hit <- vapply(
    samples,
    function(component) {
      kind <- design_expectation_kind(
        get_design(component),
        get_stages_executed(component)
      )
      kind == "expected_hits"
    },
    logical(1)
  )
  for (nm in frames) {
    component <- samples[[nm]]
    member <- frame_component_membership(component, membership)
    for (q in frames) {
      check_overlap_column(
        component[[cols[[q]]]],
        member[, q],
        overlaps$scale,
        frame = nm,
        of = q,
        col = cols[[q]],
        multi_hit = multi_hit[[q]],
        call = call
      )
    }
    check_overlap_diagonal(
      component,
      cols[[nm]],
      overlaps$scale,
      nm,
      call = call
    )
  }
  for (nm in frames) {
    check_overlap_totals(
      declared_overlap_matrix(samples[[nm]], membership, overlaps),
      nm,
      call = call
    )
  }
  check_overlap_agreement(samples, membership, overlaps, key, call = call)
  invisible(NULL)
}

#' Stop with an error for a row whose values over the frames sum to no
#' finite total
#'
#' The expected estimator weights a row by one over this sum, which can
#' overflow even when each value is finite.
#' @noRd
check_overlap_totals <- function(expectations, frame, call = caller_env()) {
  totals <- rowSums(expectations)
  bad <- !is.finite(totals) | totals <= 0 | !is.finite(1 / totals)
  if (!any(bad)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "The probabilities of a unit over the frames must sum to a
       positive, finite number.",
      "x" = "{sum(bad)} row{?s} of {.val {frame}} {?does/do} not.",
      "i" = "The expected estimator weights each row by one over that sum."
    ),
    class = "samplyr_error_stack_frames_overlaps",
    call = call
  )
}

#' Stop with an error for a unit whose rows have different values in a frame
#'
#' Every row of a unit has its value in every frame, in each component
#' that selected it and in each of its hits. All of them must be the same
#' value, compared on the probability scale. Where the frame itself selected
#' the unit, its own row is the reference, since `check_overlap_diagonal()`
#' has checked it against the selection that happened.
#' @noRd
check_overlap_agreement <- function(
  samples,
  membership,
  overlaps,
  key,
  call = caller_env()
) {
  frames <- names(samples)
  keys <- vctrs::vec_rbind(
    !!!lapply(unname(samples), function(s) {
      as.data.frame(s)[key]
    })
  )
  unit <- vctrs::vec_group_id(keys)
  if (attr(unit, "n") == nrow(keys)) {
    return(invisible(NULL))
  }
  values <- do.call(
    rbind,
    lapply(samples, declared_overlap_matrix, membership, overlaps)
  )
  row_frame <- rep(frames, vapply(samples, nrow, integer(1)))
  first_row <- match(seq_len(attr(unit, "n")), unit)
  for (q in frames) {
    own <- which(row_frame == q)
    reference <- first_row
    at <- match(seq_len(attr(unit, "n")), unit[own])
    reference[!is.na(at)] <- own[at[!is.na(at)]]
    gap <- own_frame_disagreement(values[, q], values[reference[unit], q])
    if (is_null(gap)) {
      next
    }
    abort_samplyr(
      c(
        "A unit must have the same value for a frame on every row of the
         stack.",
        "x" = "{.field {overlaps$cols[[q]]}} gives {gap$n} row{?s} a value
               for frame {.val {q}} that another row of the same unit does
               not.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} against
               {.val {signif(gap$realized, 6)}}, on the probability scale.",
        "i" = "When frame {.val {q}} selected the unit, the value of that
               selection applies, and the other rows must have it."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}

#' Turn a resolution request into the record the stack stores
#'
#' Separate from `validate_frame_stack()` because a validator returns
#' `invisible(NULL)` everywhere else in this package, and a resolver that
#' hides inside one is found by reading the call site rather than the name.
#' A declared spec passes through unchanged, and only `exante_overlaps()` has
#' anything to resolve.
#' @noRd
resolve_frame_overlaps <- function(
  samples,
  membership,
  overlaps,
  key,
  call = caller_env()
) {
  if (!is_exante_overlap_spec(overlaps)) {
    return(overlaps)
  }
  resolve_exante_overlaps(samples, overlaps, membership, key, call = call)
}

#' The values an overlap column may contain
#'
#' `multi_hit` indicates whether the frame the column describes can select a
#' unit more than once. Its values are then expected hits, or their
#' reciprocals, and neither scale has a bound at one.
#' @noRd
check_overlap_column <- function(
  value,
  member,
  scale,
  frame,
  of,
  col,
  multi_hit = FALSE,
  call = caller_env()
) {
  if (!is.numeric(value)) {
    abort_samplyr(
      c(
        "Overlap columns must be numeric.",
        "x" = "{.field {col}} in {.val {frame}} is
               {.cls {class(value)[[1]]}}."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  inside <- value[member]
  weights <- identical(scale, "weights")
  bad <- if (weights && multi_hit) {
    # A weight so small that its reciprocal overflows gives no finite value.
    which(
      is.na(inside) | inside <= 0 | (is.finite(inside) & !is.finite(1 / inside))
    )
  } else if (weights) {
    which(is.na(inside) | inside < 1)
  } else if (multi_hit) {
    which(is.na(inside) | !is.finite(inside) | inside < 0)
  } else {
    which(is.na(inside) | inside < 0 | inside > 1)
  }
  if (length(bad) > 0) {
    range_txt <- if (weights && multi_hit) {
      "positive, with a finite reciprocal"
    } else if (weights) {
      "at least {.val {1}}"
    } else if (multi_hit) {
      "nonnegative and finite"
    } else {
      "in {.code [0, 1]}"
    }
    abort_samplyr(
      c(
        paste0(
          "A unit's overlap value for a frame it belongs to must be ",
          range_txt,
          "."
        ),
        "x" = "{.field {col}} in {.val {frame}} has {length(bad)} such
               value{?s} that {?is/are} not, for units in {.val {of}}.",
        "i" = "A member that cannot be selected in a frame, such as a unit of
               size zero, has {.val {0}} on the {.val probabilities} scale and
               {.val {Inf}} on the {.val weights} scale.",
        if (multi_hit) {
          c(
            "i" = "Frame {.val {of}} can select a unit more than once, so
                   the value is an expected number of hits, or its
                   reciprocal, and is not bounded at one."
          )
        }
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  # Use zero for a value outside the frame.
  outside <- value[!member]
  if (any(!is.na(outside) & outside != 0)) {
    abort_samplyr(
      c(
        "A unit outside a frame must have no overlap value for the
       frame.",
        "x" = "{.field {col}} in {.val {frame}} is non-zero for
               {sum(!is.na(outside) & outside != 0)} unit{?s} that {?is/are}
               not in {.val {of}}.",
        "i" = "Use {.val {0}} or {.val {NA}} there."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}

#' Where a supplied or resolved own-frame value differs from the realized one
#'
#' The comparison used by both diagonal checks, with one relative tolerance
#' and one choice of the largest difference. The messages are separate,
#' because one is about a column supplied by the user and the other about a
#' value computed by samplyr.
#' @noRd
own_frame_disagreement <- function(supplied, realized) {
  # Relative at every scale, so a small value is checked as closely.
  gap <- abs(supplied - realized) / abs(realized)
  gap[which(supplied == realized)] <- 0
  gap[is.na(gap)] <- Inf
  off <- gap > 1e-6
  if (!any(off)) {
    return(NULL)
  }
  worst <- which.max(gap)
  list(n = sum(off), supplied = supplied[[worst]], realized = realized[[worst]])
}

#' @noRd
check_overlap_diagonal <- function(
  component,
  col,
  scale,
  frame,
  call = caller_env()
) {
  supplied <- component[[col]]
  realized <- if (identical(scale, "probabilities")) {
    1 / component[[".weight"]]
  } else {
    component[[".weight"]]
  }

  gap <- own_frame_disagreement(supplied, realized)
  if (!is_null(gap)) {
    abort_samplyr(
      c(
        "The overlap value of a unit in the frame that selected it must
         match its selection.",
        "x" = "{.field {col}} does not match the design weights of
               {.val {frame}} on {gap$n} row{?s}.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} supplied against
               {.val {signif(gap$realized, 6)}} realized.",
        "i" = "This column describes the selection of the component, which
               samplyr records, so the two must agree."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}

#' @noRd
check_membership_type <- function(samples, cols, call = caller_env()) {
  for (col in cols) {
    for (nm in names(samples)) {
      value <- samples[[nm]][[col]]
      if (is.logical(value)) {
        next
      }
      binary <- is.numeric(value) && all(value %in% c(0, 1, NA))
      abort_samplyr(
        c(
          "Membership columns must be {.cls logical}.",
          "x" = "{.field {col}} in {.val {nm}} is
                 {.cls {class(value)[[1]]}}.",
          if (binary) {
            c(
              "i" = "Numeric {.val {0}} and {.val {1}} are not read as
                     membership, because a number in this column would be
                     overlap information on an undeclared scale."
            )
          },
          "i" = "Convert it with {.code as.logical()} after deciding which
                 values mean membership."
        ),
        class = "samplyr_error_stack_frames_membership_type",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Missing memberships, a false diagonal, and rows in no frame at all
#' @noRd
check_membership_complete <- function(
  samples,
  membership,
  call = caller_env()
) {
  frames <- names(samples)

  for (nm in frames) {
    m <- frame_component_membership(samples[[nm]], membership)
    unresolved <- colnames(m)[apply(m, 2L, anyNA)]
    if (length(unresolved) > 0) {
      abort_samplyr(
        c(
          "Membership must be resolved for every sampled unit.",
          "x" = "{.val {nm}} has missing membership for
                 {.val {unresolved}}.",
          "i" = "Each sampled unit requires a known membership in every frame.
                 Resolve it from the registers before stacking."
        ),
        class = "samplyr_error_stack_frames_membership_missing",
        call = call
      )
    }

    own <- m[, nm]
    if (!all(own)) {
      abort_samplyr(
        c(
          "A component must belong to its own frame.",
          "x" = "{sum(!own)} row{?s} of {.val {nm}} {?is/are} false on
                 {.field {membership[[nm]]}}.",
          "i" = "A unit selected from a frame belongs to that frame, so a
                 false value means that the column and the frame do not
                 describe the same register."
        ),
        class = "samplyr_error_stack_frames_membership_diagonal",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' One unit, one membership, in every component that selected it
#'
#' A unit selected from two frames is described twice, and each row is read for
#' the composite weight. When the rows disagree about which frames list the
#' unit, the overlap is counted under two different domains, and the total is
#' overestimated. With the diagonal already checked, agreement also means a unit
#' seen in frame F is listed in F on every row. Membership of a unit seen in one
#' sample only has nothing to be checked against.
#' @noRd
check_membership_consistent <- function(
  samples,
  membership,
  key,
  call = caller_env()
) {
  # vec_rbind() casts the key pairs check_frame_key_columns() allows.
  keys <- vctrs::vec_rbind(
    !!!lapply(unname(samples), function(s) {
      as.data.frame(s)[key]
    })
  )
  pattern <- vctrs::vec_c(
    !!!lapply(unname(samples), function(s) {
      m <- frame_component_membership(s, membership)
      # One paste per frame column, not one per row.
      do.call(paste0, lapply(seq_len(ncol(m)), function(j) as.integer(m[, j])))
    })
  )
  component <- rep(names(samples), vapply(samples, nrow, integer(1)))

  pairs <- vctrs::vec_unique(vctrs::vec_cbind(keys, .pattern = pattern))
  pair_keys <- pairs[key]
  conflicted <- vctrs::vec_unique(
    vctrs::vec_slice(pair_keys, vctrs::vec_duplicate_detect(pair_keys))
  )
  if (nrow(conflicted) == 0L) {
    return(invisible(NULL))
  }
  involved <- unique(component[vctrs::vec_in(keys, conflicted)])
  shown <- key_value_labels(utils::head(conflicted, 3))
  abort_samplyr(
    c(
      "A unit selected in more than one component must have the same
       membership in each.",
      "x" = "{nrow(conflicted)} unit{?s} {?has/have} a different membership
             across {.val {involved}}, for example {.field {key}}
             {.val {shown}}.",
      "i" = "Each component's membership columns come from its own
             register. Reconcile the registers so that a unit is listed in
             the same frames wherever it was selected."
    ),
    class = "samplyr_error_stack_frames_membership_conflict",
    call = call
  )
}

#' @noRd
check_frame_key_columns <- function(samples, key, call = caller_env()) {
  frames <- names(samples)

  for (col in key) {
    without <- frames[
      !vapply(samples, function(s) col %in% names(s), logical(1))
    ]
    if (length(without) > 0) {
      abort_samplyr(
        c(
          "{.arg key} must be a column of every component.",
          "x" = "{.field {col}} is missing from {.val {without}}."
        ),
        class = "samplyr_error_stack_frames_key",
        call = call
      )
    }
  }

  for (col in key) {
    reference <- samples[[1]][[col]]
    for (nm in frames[-1]) {
      value <- samples[[nm]][[col]]
      combined <- tryCatch(
        {
          vctrs::vec_ptype2(reference, value)
          TRUE
        },
        error = function(e) FALSE
      )
      if (!share_key_types_compatible(reference, value) || !combined) {
        ordered <- is.ordered(reference) || is.ordered(value)
        abort_samplyr(
          c(
            "{.arg key} must have compatible types in every component.",
            "x" = if (is.ordered(reference) && is.ordered(value)) {
              "{.field {col}} is an ordered factor with different levels in
               {.val {frames[[1]]}} and in {.val {nm}}."
            } else {
              "{.field {col}} is {.cls {class(reference)[[1]]}} in
               {.val {frames[[1]]}} and {.cls {class(value)[[1]]}} in
               {.val {nm}}."
            },
            "i" = if (ordered) {
              "Convert {.field {col}} to character in every component."
            } else {
              "Keys are compared as values, so a number and the text of
               that number are different units."
            }
          ),
          class = "samplyr_error_stack_frames_key",
          call = call
        )
      }
    }
  }

  for (nm in frames) {
    for (col in key) {
      value <- samples[[nm]][[col]]
      if (anyNA(value)) {
        abort_samplyr(
          c(
            "{.arg key} must be known for every sampled unit.",
            "x" = "{.val {nm}} has {sum(is.na(value))} missing
                   {.field {col}} value{?s}.",
            "i" = "A unit with no key cannot be recognized in another
                   frame."
          ),
          class = "samplyr_error_stack_frames_key",
          call = call
        )
      }
    }

    # A unit drawn with replacement has a row per hit, in this phase or one
    # before.
    occurrence <- hit_columns(names(samples[[nm]]))
    columns <- c(key, occurrence)
    frame <- as.data.frame(samples[[nm]])[columns]
    if (anyDuplicated(frame) > 0) {
      abort_samplyr(
        c(
          "{.arg key} must identify a unit once within a frame.",
          "x" = "{.val {nm}} repeats {sum(duplicated(frame))}
                 {.field {key}} value{?s}.",
          if (length(occurrence) > 0) {
            c(
              "i" = "This component was drawn with replacement, so the key is
                     checked together with {.field {occurrence}}."
            )
          },
          "i" = "The same unit can appear in several frames, on one row per
                 frame. A unit on two rows of one frame is a duplicated
                 register entry."
        ),
        class = "samplyr_error_stack_frames_key",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' One recorded seed used twice is a detectable independence failure
#'
#' Lohr's assumption A3 is that the samples were selected independently. It
#' cannot be verified, but its failure by common random numbers is
#' detected, because samplyr stores the seed of each execution.
#' @noRd
warn_reused_frame_seeds <- function(samples, call = caller_env()) {
  seeds <- vapply(
    samples,
    function(s) {
      seed <- attr(s, "seed")
      if (is_null(seed)) NA_character_ else as.character(seed)
    },
    character(1)
  )

  shared <- unique(seeds[!is.na(seeds) & duplicated(seeds)])
  if (length(shared) == 0) {
    return(invisible(NULL))
  }

  frames <- vapply(
    shared,
    function(value) {
      paste(names(seeds)[!is.na(seeds) & seeds == value], collapse = " and ")
    },
    character(1)
  )

  warn_samplyr(
    c(
      "Frames selected with the same seed are not independent samples.",
      "x" = "Seed {.val {shared}}: {frames}.",
      "i" = "Give each frame its own seed. Distinct seeds do not show
             independence, and this check detects only a reused seed.",
      "i" = "A component executed with {.code seed = NULL} records no seed and
             is not checked."
    ),
    class = "samplyr_warning_frame_seed_reused",
    call = call
  )
  invisible(NULL)
}

## Membership and domains

#' The K membership indicators of one component, as a matrix
#'
#' Built from the validated columns on demand rather than stored, so the
#' components stay the only place membership lives. Constructed explicitly
#' because `vapply()` returns a vector rather than a matrix for a one-row
#' component.
#' @noRd
frame_component_membership <- function(component, membership) {
  column_matrix(
    lapply(unname(membership), function(col) as.logical(component[[col]])),
    nrow(component),
    names(membership)
  )
}

#' One column per frame, as a matrix, regardless of the number of rows
#'
#' Built explicitly and not with `vapply()`, which returns a vector and not a
#' matrix for a component of one row.
#' @noRd
column_matrix <- function(values, n_rows, frames) {
  matrix(
    unlist(values, use.names = FALSE),
    nrow = n_rows,
    ncol = length(frames),
    dimnames = list(NULL, frames)
  )
}

#' One component's declared overlaps, always as probabilities
#'
#' Built from the columns when needed, like the membership matrix, so the
#' values are stored only in the components. The conversion makes the two
#' scales equivalent, and a weight form and a probability form of the same
#' design have the same matrix. Zero marks a frame that does not contain the
#' unit, or one where its inclusion probability is zero, and both add
#' nothing to the sum of the unit.
#' @noRd
frame_component_overlaps <- function(x, nm) {
  overlaps <- attr(x, "overlaps")
  if (is_resolved_overlaps(overlaps)) {
    return(overlaps$resolved[[nm]])
  }
  declared_overlap_matrix(x[[nm]], attr(x, "membership"), overlaps)
}

#' The probability matrix of one component's declared columns
#'
#' A weight of `Inf`, for a member with probability zero, becomes zero.
#' @noRd
declared_overlap_matrix <- function(component, membership, overlaps) {
  frames <- names(overlaps$cols)
  member <- frame_component_membership(component, membership)
  values <- lapply(frames, function(q) {
    value <- as.numeric(component[[overlaps$cols[[q]]]])
    value[!member[, q]] <- 0
    if (identical(overlaps$scale, "weights")) {
      value <- ifelse(member[, q], 1 / value, 0)
    }
    value
  })
  column_matrix(values, nrow(component), frames)
}

#' The canonical label of each row's domain
#'
#' The frames of a domain are joined in C-locale byte order, so the label is
#' invariant to the order the components were given in and to the session
#' locale. Distinct labels number at most `2^K - 1`, so they are resolved once
#' per domain rather than once per row.
#' @noRd
frame_domain_labels <- function(m) {
  frames <- colnames(m)
  ord <- order(frames, method = "radix")
  m <- m[, ord, drop = FALSE]
  frames <- frames[ord]

  if (nrow(m) == 0L) {
    return(character(0))
  }

  codes <- do.call(
    paste0,
    lapply(seq_len(ncol(m)), function(j) {
      as.integer(m[, j])
    })
  )
  present <- unique(codes)
  labels <- vapply(
    present,
    function(code) {
      paste(
        frames[strsplit(code, "", fixed = TRUE)[[1]] == "1"],
        collapse = frame_domain_separator
      )
    },
    character(1)
  )
  unname(labels[match(codes, present)])
}

## Conversion

#' Row-bind a frame stack for inspection, not for estimation
#'
#' @description
#' Returns a plain data frame with every component's rows, a `.frame` column
#' naming the component a row came from, and a `.domain` column naming the set
#' of frames the unit belongs to. It is the view to look at, join against, or
#' pass to another package.
#'
#' It is deliberately not a `tbl_sample` and not a `frame_stack`. A unit
#' listed in two frames may appear on two rows with two different design
#' weights, so summing the weight column estimates nothing. Being a plain data
#' frame is what stops it reaching [as_svydesign()] as though it were one
#' sample. Restoring a class attribute does not turn it back into a stack, and
#' modifying it does not touch the components.
#'
#' `.domain` is a label for reading. Statistical code uses the membership
#' columns, which are kept unchanged, and never parses it back.
#'
#' @param x A `frame_stack`.
#' @param ... Not used.
#'
#' @return A data frame with `.frame` and `.domain` first, then the columns of
#'   the components.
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
#' view <- as.data.frame(frames)
#' table(view$.domain)
#'
#' @family multiple frames
#' @export
as.data.frame.frame_stack <- function(x, ...) {
  rlang::check_dots_empty()
  membership <- attr(x, "membership")

  parts <- lapply(names(x), function(nm) {
    part <- as.data.frame(x[[nm]])
    cbind(
      .frame = rep(nm, nrow(part)),
      .domain = frame_domain_labels(
        frame_component_membership(part, membership)
      ),
      part,
      stringsAsFactors = FALSE
    )
  })
  out <- as.data.frame(dplyr::bind_rows(parts))
  rownames(out) <- NULL
  out
}

#' The number of rows of each domain, in canonical label order
#' @noRd
frame_domain_counts <- function(x) {
  membership <- attr(x, "membership")
  labels <- unlist(
    lapply(x, function(component) {
      frame_domain_labels(frame_component_membership(component, membership))
    }),
    use.names = FALSE
  )
  counts <- table(labels)
  counts[order(names(counts), method = "radix")]
}
