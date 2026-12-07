## Overlapping frames covering one target population

# These independently sampled frames overlap on one target population.

#' The separator between frame names in a domain label
#'
#' Frame names carrying it are refused, so the label stays reversible.
#' @noRd
frame_domain_separator <- "+"

#' @noRd
frame_stack_columns <- c(".frame", ".domain")

#' Stack samples selected from overlapping frames
#'
#' @description
#' Collects two or more samples, each selected from a frame that covers part
#' of one target population, into a single object that records which frames
#' every sampled unit belongs to. Frame A and frame B are two registers of the
#' same people, and a unit listed in both had two chances of being selected.
#'
#' The samples are selected independently: two designs, two frames, two seeds,
#' two calls to [execute()]. Nothing about selection is shared, so nothing is
#' combined until here.
#'
#' @details
#' # Membership is declared, and it is logical
#'
#' `membership` maps each frame's name to the column saying whether a unit
#' belongs to that frame. Every component must carry all of the columns, not
#' only its own: a unit selected from frame A has to say whether it was also
#' listed in frame B, and that is the information compositing needs. An
#' unresolved membership is an error rather than `NA`.
#'
#' Membership columns must be `logical`. Integer `0` and `1` are refused
#' rather than read, because numeric overlap information is a different input
#' on a different scale.
#'
#' # Independence is assumed, and two violations of it are detectable
#'
#' The variance of a stack adds the variances of its components, which holds
#' only when the frames were sampled independently. Two components carrying
#' the same recorded seed warn with `samplyr_warning_frame_seed_reused`. A
#' component executed with `seed = NULL` records no seed and never warns, so
#' a deterministic take-all component is exempt unless it was given a seed
#' it did not use.
#'
#' Two components drawn on the same permanent random numbers select together
#' whatever their seeds. They count as such when a unit they share holds the
#' same PRN value in both and that value has more than six decimals, a tie
#' that independent PRNs at full precision give with negligible probability.
#' The units compared are the rows they selected outside certainty and, with
#' [exante_overlaps()], the register units that faced a random selection at
#' a stage the component executed. A certainty, a unit of size zero or a
#' stage that did not run draws nothing on a PRN. An expected hit count of
#' one is not a certainty. They also count as such when more than half of
#' the units they share hold the same value. The stack keeps its weights and
#' point estimates, and its variance exports refuse it. A register other
#' than the frame [execute()] used cannot show which PRN the draw read, so a
#' tie found only in such a register warns instead, as does a single tie on
#' the PRN column of a sample that does not hold the values its draw used.
#' A PRN one component
#' recorded at selection is compared with the other component's register
#' when that register is the frame [execute()] used. When fewer units share
#' a value of six decimals or fewer, which independent PRNs stored with few decimals can do
#' by chance, the exports warn (`samplyr_warning_frame_stack_prn_shared`): if
#' those units were drawn on shared numbers, the variance leaves out the
#' covariance of their selections, and a unit with a large value can carry
#' most of the variance.
#' None of these checks establishes independence. Distinct seeds and
#' distinct PRN columns are not evidence of it: a PRN updated as `1 - prn`,
#' for instance, couples two frames without a shared value. A stack of
#' coordinated frames needs a variance estimator that carries the covariance
#' between them, which these exports do not.
#'
#' # What it does not do
#'
#' It does not composite the weights. Which compositing factor to use, and
#' whether it should follow Hartley, the multiplicity estimator or
#' pseudo-maximum-likelihood, depends on the estimand and on the design
#' effects, so it is an estimation-time choice rather than a property of the
#' stack. The components keep their own design weights, unchanged.
#'
#' It does not assert that the frames together cover the target population.
#' That is an assumption about the registers, not something this call can
#' establish, which is why the verb is not named after the union. The
#' estimates are those of the units some frame can select, and a study
#' variable must measure the same quantity whichever frame selected the
#' unit. With [exante_overlaps()], the print counts the units of the
#' registers whose chances sum to zero over the frames, which no estimate
#' covers.
#'
#' @param ... Two or more named samples, one per frame, each an executed
#'   `tbl_sample`. The names are the frame names and they appear in the
#'   `.domain` labels, so none may contain `+`.
#' @param membership A named character vector mapping every frame name to the
#'   column holding that frame's membership indicator, in the same direction
#'   as `c(frame_name = "column_name")`. Every component must contain every
#'   one of the columns. A unit selected in more than one component must
#'   have the same membership in each, matched by `key`, or the stack is
#'   refused. The
#'   membership of a unit selected in one component only has nothing to be
#'   compared with, so it is taken as given.
#' @param key The column identifying the target-population unit, present in
#'   every component, bare or as `.data[[v]]`, or several with `c()` that
#'   together identify it, such as `c(region, ea_id)`. The same unit may be
#'   selected from several frames, so the key repeats across components on
#'   purpose. Within a component it must be unique, or unique per selection
#'   occurrence where the component replicates rows with replacement.
#' @param overlaps Optional. The probability, or the weight, each sampled unit
#'   *would have had* in every frame, including the frames it was not selected
#'   from. Name the columns holding them with [declared_overlaps()], which
#'   states the scale, since it is never inferred from the values. Or name the
#'   registers with [exante_overlaps()] and let samplyr resolve the chances
#'   from each component's own design, exact by default (approximate targets
#'   need `allow_approximate = TRUE`) and checked against what the execution
#'   produced. For a frame drawn with replacement or with minimum
#'   replacement, the value is the unit's expected number of hits in that
#'   frame, or its reciprocal on the weight scale, and it is not bounded at
#'   one. For a partial sample the value is that of the stages it executed.
#'   Required by `estimator = "expected"` at
#'   export and unused by the default estimator, which reads membership
#'   alone.
#'
#' @return An object of class `frame_stack`: a named list of the component
#'   samples, unchanged, carrying the membership mapping, the key, and any
#'   overlap record. It is not a `tbl_sample` and not a data frame. `[[`
#'   returns an intact component, and [as.data.frame()] gives the row-bound
#'   inspection view.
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
#' @seealso [as.data.frame.frame_stack()] for the row-bound view,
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
        "i" = "Map every frame name to the column holding its membership
               indicator: {.code membership = c(frame = \"column\")}.",
        "i" = "It is what says which frames a sampled unit belongs to, and no
               column name can be inferred from a frame name."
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
#' PRNs are continuous uniforms, so two components holding the same value
#' for a unit drew it from one copy. The values are those the sample
#' recorded at execution, and the PRN column where no record holds them.
#' Rows outside certainty are matched on the key. With registers given to
#' `exante_overlaps()`, the register PRNs of the units each component drew
#' on, from `register_stage_prns()`, are compared as well, which reaches
#' units only one frame selected. A register other than the frame execute()
#' used cannot vouch for its PRNs, so its ties only warn. The PRNs one frame
#' recorded are also compared with the other frame's exact register, where a
#' full-precision tie couples the pair even when the first register is not
#' exact. That comparison often holds a single unit, so no majority is read.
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
#' The frame execute() used holds the values the draw read, which an edit of
#' the sample's PRN column after the draw does not change. A unit the
#' register shows facing no random selection is dropped.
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
#' Rows taken with certainty at a stage are left out of it.
#' @return A list of `recorded`, the values from the sample's record, and
#'   `column`, those read from the PRN column of a stage the record does not
#'   hold. Each is a data frame of the key columns and `.prn`, or NULL.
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

#' A pair's PRN ties, as the source holding ties that compares more units
#' counts them
#' @param counts A list of `prn_shared_counts()` results, one per source.
#' @noRd
prn_tie_phrase <- function(pair, counts) {
  counts <- Filter(function(n) n[["tied"]] > 0L, counts)
  n <- counts[[which.max(vapply(counts, `[[`, 0L, "common"))]]
  sprintf("%s (%d of %d units)", pair, n[["tied"]], n[["common"]])
}

#' How many units two frames hold, and how many carry the same PRN in both
#'
#' Frames drawn on the same PRNs share them for nearly every unit they have
#' in common, which couples them. A tie on a value with more than six
#' decimals cannot come from independent PRNs, so it couples them too.
#' Independent PRNs stored with few decimals can tie for a unit by chance,
#' so a minority of such ties is a warning.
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
#' afterwards does not change them. `NA` marks a row the stage took with
#' certainty, and `NULL` a stage the record does not hold.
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

#' Refuse the variance of a stack whose frames share PRN draws
#' @noRd
check_stack_prn_coupling <- function(x, fn_name, call = caller_env()) {
  coupled <- attr(x, "prn_coupled")
  tied <- attr(x, "prn_tied")
  if (length(coupled) == 0L && length(tied) > 0L) {
    cli_warn(
      c(
        "Frames {tied} hold the same permanent random number for some
         units they share.",
        "i" = "If those units were drawn on shared numbers, their selections
               in the frames are dependent, and the variance, which adds the
               frames' variances, leaves out that covariance. A unit with a
               large value can carry most of it.",
        "i" = "PRNs stored with few decimals also tie by chance. Draw each
               frame on permanent random numbers of its own for a variance
               the stack can carry."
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
      "{.fn {fn_name}} cannot read the frames of this stack as independent
       samples.",
      "x" = "Frames {coupled} hold the same permanent random numbers for a
             unit, so they selected together, and the stack's variance would
             add their variances as if they had not.",
      "i" = "The weights and point estimates hold. For a variance, draw each
             frame on permanent random numbers of its own."
    ),
    class = "samplyr_error_frame_stack_coupled",
    call = call
  )
}

#' Declare the overlap values and the scale they are on
#'
#' @description
#' Builds the overlap specification [stack_frames()] takes as `overlaps`. It
#' names, for every frame, the column holding the chance a unit would have
#' been selected from that frame, including the frames it was not selected
#' from, and states which scale those columns are on.
#'
#' It is the declaring half of a pair. [exante_overlaps()] is the other:
#' rather than naming columns that already hold the chances, it names the
#' registers and lets samplyr resolve them from each frame's own design.
#'
#' @details
#' The scale is declared rather than inferred from the values.
#' `survey::multiframe()` infers it, reading a matrix as weights when no
#' non-zero entry in some frame falls below one, which is reachable whenever a
#' frame is a census or its overlapping units are certainties. samplyr
#' produces those routinely, so the value that decides the reading is a value
#' this package generates on purpose.
#'
#' `"probabilities"` and `"weights"` are reciprocal statements of the same
#' thing, and the record normalizes either to probabilities, so the two are
#' interchangeable once the scale is stated. `scale` has no default for the
#' same reason it is not inferred: a probability of one and a weight of one
#' are the same number.
#'
#' A probability lies between zero and one, and a weight is at least one.
#' The column of a frame drawn with replacement or with minimum replacement
#' is read differently. On the `"probabilities"` scale it holds the expected
#' number of times the unit is selected from that frame, and on the
#' `"weights"` scale the reciprocal of that number. Neither is bounded at
#' one. The rule follows the stages the frame the column describes has
#' executed, in every component that carries the column, so a partial sample
#' whose stages with replacement are still to come is bounded at one.
#'
#' A member with no chance in another frame, such as a unit of size zero there,
#' takes `0` on the `"probabilities"` scale and `Inf` on the `"weights"` scale.
#' Any other weight must have a finite reciprocal, and a unit's values must sum
#' to a finite number over the frames. A selected row's value in its own frame
#' is the one its weight records, so it is never zero. Every row of a unit
#' states the same value for each frame, whichever component selected it, in
#' each of its hits, and whether or not that frame selected it.
#'
#' @param ... One named argument per frame, giving the column name as a
#'   string: `declared_overlaps(area = "pi_area", list = "pi_list")`.
#' @param scale Which quantity the columns hold, `"probabilities"` or
#'   `"weights"`. Required, and matched by exact name.
#'
#' @return An object of class `samplyr_overlap_spec`, carrying the declared
#'   scale and the column mapping, for `stack_frames()`'s `overlaps` argument.
#'
#' @seealso [exante_overlaps()] to resolve the chances from the registers
#'   instead of naming columns that hold them
#'
#' @examples
#' declared_overlaps(area = "pi_area", list = "pi_list",
#'                   scale = "probabilities")
#'
#' declared_overlaps(area = "w_area", list = "w_list", scale = "weights")
#'
#' @family multiple frames
#' @export
declared_overlaps <- function(..., scale) {
  if (missing(scale)) {
    abort_samplyr(
      c(
        "{.arg scale} must be given.",
        "i" = "Say whether the columns hold {.val probabilities} or
               {.val weights}.",
        "i" = "It is never inferred from the values: a probability of one and
               a weight of one are the same number."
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

#' A declared overlap scale and the columns carrying it
#'
#' A value rather than an expression marker, unlike `complete_links()` on the
#' other feature. That marker names a column of a data frame and has to be
#' evaluated in its mask, whereas this one carries strings and a scale, so
#' making it a value keeps it composable in the same way the `membership`
#' argument beside it already is.
#' @noRd
new_overlap_spec <- function(scale, args, call = caller_env()) {
  nms <- names(args) %||% rep("", length(args))
  ok <- vapply(args, is_scalar_string, logical(1))
  if (length(args) == 0L || !all(nzchar(nms)) || !all(ok)) {
    abort_samplyr(
      c(
        "Every frame's overlap column must be named and given as a string.",
        "i" = "{.code declared_overlaps(frame = \"column\", ...,
               scale = \"{scale}\")}, one entry per frame."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  if (anyDuplicated(nms) > 0) {
    abort_samplyr(
      c(
        "Each frame may be named once.",
        "x" = "Repeated: {.val {unique(nms[duplicated(nms)])}}."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  cols <- vapply(args, identity, character(1))
  names(cols) <- nms
  if (anyDuplicated(unname(cols)) > 0) {
    abort_samplyr(
      c(
        "Each frame needs its own overlap column.",
        "x" = "{.field {unique(cols[duplicated(unname(cols))])}} is given for
               more than one frame."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  structure(
    list(scale = scale, cols = cols),
    class = "samplyr_overlap_spec"
  )
}

#' @noRd
is_overlap_spec <- function(x) {
  inherits(x, "samplyr_overlap_spec")
}

#' A stack of frames is a collection, not a sample
#'
#' The components are separately weighted samples of overlapping registers.
#' Row-binding them would double-count every unit listed in two frames, and
#' what to do about that is an estimation-time decision, so the object keeps
#' the components apart and keeps each one's receipt with it.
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

#' @noRd
is_frame_stack <- function(x) {
  inherits(x, "frame_stack")
}

#' The designs that rebuild a collection, without its data
#'
#' What [read_design()] returns for a frame collection file, standing to a
#' `frame_stack` as a `sampling_design` stands to a `tbl_sample`: the
#' components' designs and execution receipts, the membership mapping, the
#' key, and any declared overlaps. [replay_design()] executes each component
#' against its register and stacks the results.
#'
#' A named list rather than a tibble, for the reason `frame_stack` is one:
#' the component boundaries and their separate receipts have to survive.
#' @noRd
new_frame_stack_design <- function(designs, membership, key, overlaps = NULL) {
  structure(
    designs,
    membership = membership,
    key = key,
    overlaps = overlaps,
    class = "frame_stack_design"
  )
}

#' @noRd
is_frame_stack_design <- function(x) {
  inherits(x, "frame_stack_design")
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
        "Each frame needs its own membership column.",
        "x" = "{.field {unique(map[duplicated(unname(map))])}} is given for
               more than one frame.",
        "i" = "One column shared by two frames would make every unit belong to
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
        "{.arg overlaps} is a record {.fn stack_frames} already resolved.",
        "x" = "It holds one chance per selected unit, which describes the
               components it was resolved against and no others.",
        "i" = "Pass the {.fn exante_overlaps} request again. It names the
               registers, and resolving it against these components is what
               makes the chances theirs."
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
        "i" = "The scale is declared, never read off the values: a
               probability of one and a weight of one are the same number."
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
#' `why` says what the caller needs the key for, shown when it is missing.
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

#' A key as the call that gives it: a bare column, or `c()` of several
#' @noRd
frame_key_expr <- function(key) {
  if (length(key) == 1L) {
    return(rlang::sym(key))
  }
  rlang::call2("c", !!!rlang::syms(key))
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
        "{.fn stack_frames} stacks two or more frames.",
        "x" = "{length(samples)} {?was/were} given.",
        "i" = "A single frame is already a sample: use it directly, or export
               it with {.fn as_svydesign}."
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
        "i" = "The name is the frame's name and it labels the domains:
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
        "i" = "Two frames sharing a name cannot be told apart in a domain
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
        "i" = "It joins the frame names in a {.field .domain} label, so a name
               carrying it would make the label ambiguous."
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
        "{.fn stack_frames} takes executed samples.",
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
  }
  invisible(NULL)
}

#' What to tell someone whose component is not a sample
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
        "{.fn stack_frames} generates columns a component already carries as
         data.",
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
          "Every component must carry every membership column.",
          "x" = "{.field {col}} is missing from {.val {without}}.",
          "i" = "A unit selected from one frame has to say whether it is
                 listed in the others, which is what a composite weight needs."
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
#' The values say what a unit's chance of selection would have been in a frame
#' it may not have been selected from, so nothing about them can be checked
#' against the realized sample except the diagonal. That diagonal is worth a
#' great deal: samplyr knows what the design weight actually was, so a
#' supplied own-frame value that disagrees with it is caught here rather than
#' becoming a variance nobody can trace.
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
               carr{?ies/y} shared weights.",
        "i" = "A shared weight is a realized quantity, not an inverse
               inclusion probability, so it cannot stand as the value a unit
               would have had in this frame.",
        "i" = "The probability that a target unit is reached at all is a
               joint-inclusion quantity over its linked source units, and it
               is not derived here."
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
          "Every component must carry every overlap column.",
          "x" = "{.field {col}} is missing from {.val {without}}.",
          "i" = "The expected estimator needs a unit's chance in the frames
                 it was not selected from, so every component states all of
                 them."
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

#' Refuse a row whose chances over the frames do not sum to a usable total
#'
#' The expected estimator weights a row by one over this sum, which each
#' value can leave finite while their sum overflows.
#' @noRd
check_overlap_totals <- function(expectations, frame, call = caller_env()) {
  totals <- rowSums(expectations)
  bad <- !is.finite(totals) | totals <= 0 | !is.finite(1 / totals)
  if (!any(bad)) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "A unit's chances over the frames must sum to a positive, finite
       number.",
      "x" = "{sum(bad)} row{?s} of {.val {frame}} {?does/do} not.",
      "i" = "The expected estimator weights each row by one over that sum."
    ),
    class = "samplyr_error_stack_frames_overlaps",
    call = call
  )
}

#' Refuse a unit whose rows state different chances in one frame
#'
#' Every row of a unit states its chance in every frame, in each component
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
        "A unit must state the same chance in a frame on every row of the
         stack.",
        "x" = "{.field {overlaps$cols[[q]]}} gives {gap$n} row{?s} a value
               for frame {.val {q}} that another row of the same unit does
               not.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} against
               {.val {signif(gap$realized, 6)}}, on the probability scale.",
        "i" = "Where frame {.val {q}} selected the unit, its own value is
               the selection that happened, and the other rows take it."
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

#' The values one overlap column may hold
#'
#' `multi_hit` says whether the frame the column describes can select a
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
    # A weight so small its reciprocal overflows states no finite chance.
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
        "i" = "A member with no chance in a frame, such as a unit of size
               zero, takes {.val {0}} on the {.val probabilities} scale and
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

  # Use zero for a chance outside the frame.
  outside <- value[!member]
  if (any(!is.na(outside) & outside != 0)) {
    abort_samplyr(
      c(
        "A unit outside a frame has no overlap value for it.",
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

#' The one overlap value samplyr can check against what actually happened
#' Where a supplied or resolved own-frame value parts from the realized one
#'
#' The comparison itself, in one place. Both diagonal checks used the same
#' relative tolerance and the same worst-offender pick, written twice, which
#' is the part that could drift silently. The messages stay separate: one is
#' about a column a user supplied and the other about a chance samplyr
#' resolved, and they say different things.
#' @noRd
own_frame_disagreement <- function(supplied, realized) {
  # Relative at every scale, so a rare unit's chance is checked as closely.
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
        "A frame's own overlap value must be the selection that happened.",
        "x" = "{.field {col}} disagrees with {.val {frame}}'s design weights
               on {gap$n} row{?s}.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} supplied against
               {.val {signif(gap$realized, 6)}} realized.",
        "i" = "The own-frame column describes this component's own selection,
               which samplyr already computed, so the two have to agree."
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
              "i" = "Numeric {.val {0}} and {.val {1}} are refused rather than
                     read as membership: a number on this column is overlap
                     information on an undeclared scale."
            )
          },
          "i" = "Convert it with {.code as.logical()} once you have decided
                 which values mean membership."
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
          "i" = "An unknown membership is not a domain. Resolve it against the
                 registers before stacking."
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
          "i" = "The diagonal says the unit was reachable through the frame it
                 was selected from, so a false entry means the column and the
                 frame do not describe the same register."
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
#' A unit selected from two frames is described twice, and the composite
#' weight reads each row. When the rows disagree about which frames list the
#' unit, the overlap is counted under two different domains: two censuses
#' whose registers disagreed on 100 overlap units estimated the total 16.6
#' percent high. With the diagonal already checked, agreement also means a
#' unit seen in frame F is listed in F on every row. Membership of a unit
#' seen in one sample only has nothing to be checked against.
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
      "x" = "{nrow(conflicted)} unit{?s} disagree{?s/} on membership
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
      if (!share_key_types_compatible(reference, value)) {
        abort_samplyr(
          c(
            "{.arg key} must hold the same kind of value in every component.",
            "x" = "{.field {col}} is {.cls {class(reference)[[1]]}} in
                   {.val {frames[[1]]}} and {.cls {class(value)[[1]]}} in
                   {.val {nm}}.",
            "i" = "Keys are compared as values, so a number and the text of
                   that number are different units."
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
              "i" = "This component replicates rows with replacement, so the
                     key was checked together with {.field {occurrence}}."
            )
          },
          "i" = "The same unit may appear in several frames, and does so on
                 one row per frame. Twice in one frame is a duplicated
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
#' cannot be verified, but the common-random-number version of breaking it
#' leaves a record, because samplyr stores the seed each execution used.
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

  cli_warn(
    c(
      "Frames selected from the same seed are not independent samples.",
      "x" = "Seed {.val {shared}}: {frames}.",
      "i" = "Give each frame its own seed. Distinct seeds are not evidence of
             independence; this detects one recorded mistake and nothing
             more.",
      "i" = "A component executed with {.code seed = NULL} records none and is
             not compared."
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

#' One column per frame, as a matrix, whatever the component's height
#'
#' Constructed explicitly rather than with `vapply()`, which returns a vector
#' rather than a matrix for a one-row component. Three callers built the same
#' shape by hand.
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
#' Built from the columns on demand, like the membership matrix, so the
#' components stay the only place the values live. Normalizing here is what
#' lets the two scales be interchangeable: a weight form and a probability
#' form of the same design produce the same matrix. Zero marks a frame the
#' unit does not belong to, or one where it has no chance, and either adds
#' nothing to the unit's sum.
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
#' A weight of `Inf`, a member's chance of zero, becomes zero.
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
#' hand to another package.
#'
#' It is deliberately not a `tbl_sample` and not a `frame_stack`. A unit
#' listed in two frames may appear on two rows carrying two different design
#' weights, so summing the weight column estimates nothing. Being a plain data
#' frame is what stops it reaching [as_svydesign()] as though it were one
#' sample. Restoring a class attribute does not turn it back into a stack, and
#' modifying it does not touch the components.
#'
#' `.domain` is a label for reading. Statistical code uses the membership
#' columns, which are carried through unchanged, and never parses it back.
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

#' How many rows each domain holds, in canonical label order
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
