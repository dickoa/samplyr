#' Stop with an error for a component exported as drawn with replacement
#'
#' The dual-frame variance of survey builds the pairwise terms of each
#' component from the selection probabilities of its units, as for a draw
#' without replacement, regardless of the correction of the component. A
#' component exported with no finite correction, such as a draw by `srswr`,
#' a PPS draw with replacement or minimum replacement, or a finalized
#' reserve exported by ultimate clusters, then has its variance understated.
#' The replicate export keeps the variance of each frame.
#' @noRd
check_multiframe_component_replacement <- function(
  designs,
  frames,
  call = caller_env()
) {
  drawn_wr <- vapply(
    designs,
    function(d) {
      if (inherits(d, "pps")) {
        return(FALSE)
      }
      popsize <- d$fpc$popsize
      is_null(popsize) || any(is.infinite(popsize[, 1]))
    },
    logical(1)
  )
  if (!any(drawn_wr)) {
    return(invisible(NULL))
  }
  drawn_wr <- frames[drawn_wr]
  abort_samplyr(
    c(
      "{.fn as_svydesign} cannot composite a frame exported as drawn with
       replacement.",
      "x" = "{cli::qty(length(drawn_wr))}Frame{?s} {.val {drawn_wr}}
             {?has/have} no finite population correction.",
      "i" = "{.fn survey::multiframe} computes the variance of each frame from
             the selection probabilities of its units as for a draw without
             replacement, which understates the variance of a draw with
             replacement.",
      "i" = "Use {.fn as_svrepdesign} on the stack, whose replicates keep the
             variance of each frame."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Stop with an error for a component drawn with unequal probabilities
#' without replacement
#'
#' survey exports such a frame with Brewer's approximation, which
#' `survey::multiframe()` does not support. It builds the pairwise terms of
#' the frame as for equal-probability sampling without replacement, which
#' can give a negative variance for a Brewer frame with `theta = 1`. A frame
#' with a separate `pps` object, such as Poisson sampling, keeps its terms,
#' and a census of the frame has no pairwise terms.
#' @noRd
check_multiframe_component_unequal <- function(
  x,
  designs,
  frames,
  call = caller_env()
) {
  unequal <- vapply(
    seq_along(designs),
    function(q) {
      if (inherits(designs[[q]], "pps")) {
        return(FALSE)
      }
      design <- get_design(x[[q]])
      df <- as.data.frame(x[[q]])
      any(vapply(
        get_stages_executed(x[[q]]),
        function(k) {
          prob <- spec_stage_prob(df, k)
          stage_unequal_wor(design$stages[[k]]$draw_spec) &&
            !(length(prob) > 0L && all(is_certainty_probability(prob)))
        },
        logical(1)
      ))
    },
    logical(1)
  )
  if (!any(unequal)) {
    return(invisible(NULL))
  }
  unequal <- frames[unequal]
  abort_samplyr(
    c(
      "{.fn as_svydesign} cannot composite a frame drawn with unequal
       probabilities without replacement.",
      "x" = "{cli::qty(length(unequal))}Frame{?s} {.val {unequal}} {?is/are}
             exported with Brewer's approximation, which {.fn
             survey::multiframe} does not support. The frame is treated as
             drawn with equal probabilities, and the variance can be negative.",
      "i" = "Use {.fn as_svrepdesign} on the stack, whose replicates keep the
             variance of each frame."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Stop with an error for a component with a single sampled unit in a stratum
#'
#' `survey::multiframe()` estimates the variance of a stratum from the pairs of
#' its sampled units. With one unit, only the square of its value is left, not
#' centered at a mean, and `survey.lonely.psu` is not read. The units of a
#' Poisson frame, exported as a `pps` object, are independent and form no pairs.
#' @noRd
check_multiframe_component_single <- function(
  designs,
  frames,
  call = caller_env()
) {
  single <- vapply(
    designs,
    function(d) !inherits(d, "pps") && any(single_unit_rows(d, 1L)),
    logical(1)
  )
  if (!any(single)) {
    return(invisible(NULL))
  }
  single <- frames[single]
  abort_samplyr(
    c(
      "{.fn as_svydesign} cannot composite a frame with a single sampled unit in
       a stratum.",
      "x" = "{cli::qty(length(single))}Frame{?s} {.val {single}} {?has/have}
             such a stratum. {.fn survey::multiframe} does not center the value
             of its unit, regardless of {.code survey.lonely.psu}, and the
             variance is usually too large.",
      "i" = "Set {.code options(survey.lonely.psu = \"adjust\")} and use
             {.fn as_svrepdesign} on the stack, or select at least two units in
             each stratum."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Stop with an error for a component whose stages the dual-frame estimator
#' of survey cannot read
#'
#' `survey::multiframe()` checks each component with one selection
#' probability per stage, and a multi-stage export has one for the whole
#' design.
#' @noRd
check_multiframe_component_stages <- function(
  designs,
  frames,
  call = caller_env()
) {
  for (q in seq_along(designs)) {
    d <- designs[[q]]
    if (inherits(d, "pps") || NCOL(d$cluster) <= NCOL(d$allprob)) {
      next
    }
    abort_samplyr(
      c(
        "{.fn as_svydesign} cannot composite frame {.val {frames[[q]]}},
         drawn in {NCOL(d$cluster)} stages.",
        "x" = "{.fn survey::multiframe} requires one selection probability per
               stage, and the export of a multi-stage sample has one for the
               whole design.",
        "i" = "{.fn as_svrepdesign} replicates the stages of each frame and
               composites the replicate weights."
      ),
      class = "samplyr_error_survey_multiframe_stages",
      call = call
    )
  }
  invisible(NULL)
}

#' Two arguments of the export of a component that a stack does not accept
#'
#' Both would otherwise be passed to every component. `pps` describes the
#' joint probabilities of one design, so passing it to both gives a wrong
#' variance and no error from survey, and `method` applies to the two-phase
#' export, which a component may not use.
#' @noRd
check_multiframe_dots <- function(dots, call = caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  if ("pps" %in% nms) {
    abort_samplyr(
      c(
        "{.arg pps} describes one component, not a stack.",
        "i" = "A joint-probability matrix belongs to the design that produced
               it, and passing it to every component would give a variance
               computed from the wrong probabilities.",
        "i" = "Export the component alone with {.code
               as_svydesign(frames[[\"<frame name>\"]], pps = ...)} to inspect
               it."
      ),
      class = "samplyr_error_survey_multiframe_argument",
      call = call
    )
  }
  if ("method" %in% nms) {
    abort_samplyr(
      c(
        "{.arg method} is an argument of the two-phase export.",
        "i" = "A component of a stack is exported with {.fn survey::svydesign},
               and a two-phase component is not supported."
      ),
      class = "samplyr_error_survey_multiframe_argument",
      call = call
    )
  }

  check_forwarded_args(
    dots,
    owned = c("estimator", "theta", "nest", "systematic_variance"),
    # `nest` is used here and `pps` was rejected above.
    accepted = setdiff(svydesign_accepted_args, "pps"),
    derived = svydesign_derived_args,
    forwarded_to = "survey::svydesign",
    call = call
  )
}

#' The components that the dual-frame estimator of survey accepts
#'
#' As in `survey_validate_phase_support()`, the limit belongs to the export
#' and not to the design, so `stack_frames()` accepts any number of frames
#' and the error is raised here.
#' @noRd
survey_validate_multiframe_support <- function(
  x,
  fn_name,
  call = caller_env()
) {
  if (length(x) != 2L) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} supports stacks of two frames only.",
        "i" = "This stack has {length(x)}.",
        "i" = "{.fn survey::multiframe} combines two frames. The multiplicity
               estimator is defined for any number of frames, and {.fn
               as_svrepdesign} exports a stack of more than two."
      ),
      class = "samplyr_error_survey_multiframe_unsupported",
      call = call
    )
  }

  shared <- names(x)[vapply(
    x,
    function(component) {
      identical(sample_weight_contract(component), "shared")
    },
    logical(1)
  )]
  if (length(shared) > 0) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} cannot composite a shared estimation weight.",
        "x" = "{cli::qty(length(shared))}Frame{?s} {.val {shared}} {?has/have}
               weights shared from another population.",
        "i" = "A shared weight is linearized as its source-target
               contributions, and {.fn survey::multiframe} requires one
               selection probability per row, which a contribution is not.",
        "i" = "Export that component alone with {.code
               as_svydesign(frames[[\"<frame name>\"]])}, which accepts the
               contributions, or the whole stack with {.fn as_svrepdesign}."
      ),
      class = "samplyr_error_survey_weight_contract",
      call = call
    )
  }

  twophase <- names(x)[vapply(
    x,
    function(component) {
      survey_phase_info(component)$is_twophase
    },
    logical(1)
  )]
  if (length(twophase) > 0) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} cannot export a stack that contains a two-phase component.",
        "x" = "{cli::qty(length(twophase))}Frame{?s} {.val {twophase}}
               {?is/are} two-phase.",
        "i" = "A two-phase sample is exported with {.fn survey::twophase}, and
               {.fn survey::multiframe} accepts only designs built by {.fn
               survey::svydesign}."
      ),
      class = "samplyr_error_survey_multiframe_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' The compositing factor, resolved rather than forwarded
#' @noRd
resolve_multiframe_theta <- function(theta, call = caller_env()) {
  # Multiplicity uses equal frame shares rather than survey's theta default.
  if (is_null(theta)) {
    return(0.5)
  }
  validate_multiframe_theta(theta, call = call)
}

#' @noRd
validate_multiframe_theta <- function(theta, call = caller_env()) {
  if (
    !is.numeric(theta) ||
      length(theta) != 1L ||
      is.na(theta) ||
      !is.finite(theta) ||
      theta < 0 ||
      theta > 1
  ) {
    abort_samplyr(
      c(
        "{.arg theta} must be a single number between 0 and 1.",
        "x" = "Got {.code {as_label(theta)}}.",
        "i" = "It is the share of the weight of an overlapping unit through the
               first frame, and the share through the second frame is {.code 1
               - theta}.",
        "i" = "Use {.code theta = NULL} for the multiplicity estimator."
      ),
      class = "samplyr_error_survey_multiframe_theta",
      call = call
    )
  }
  theta
}

#' What the expected estimator requires, and what it does not accept
#'
#' Each error prevents a wrong number: the estimator has no meaning without
#' overlaps, it does not use `theta`, and neither a shared weight nor a weight
#' adjusted at finalization is an inverse inclusion probability.
#' @noRd
check_multiframe_estimator <- function(
  x,
  estimator,
  theta,
  fn_name,
  call = caller_env()
) {
  if (identical(estimator, "constant")) {
    return(invisible(NULL))
  }
  if (identical(estimator, "pml")) {
    return(check_multiframe_pml(x, theta, call = call))
  }

  shared <- names(x)[vapply(
    x,
    function(component) {
      identical(sample_weight_contract(component), "shared")
    },
    logical(1)
  )]
  if (length(shared) > 0) {
    abort_samplyr(
      c(
        "{.code estimator = \"expected\"} cannot be used with a component
         whose weights were shared from another population.",
        "x" = "{cli::qty(length(shared))}Frame{?s} {.val {shared}} {?has/have}
               shared weights.",
        "i" = "The estimator combines inverse inclusion probabilities
               harmonically. A shared weight is a random quantity whose
               expectation gives an unbiased total, and no unbiasedness result
               covers the harmonic combination of such realized values.",
        "i" = "Use {.code estimator = \"constant\"}, whose factors apply to
               components that are each unbiased for their domain."
      ),
      class = "samplyr_error_survey_weight_contract",
      call = call
    )
  }

  settled <- names(x)[vapply(
    x,
    function(component) {
      !is_null(sample_reserve_settlement(component))
    },
    logical(1)
  )]
  if (length(settled) > 0) {
    abort_samplyr(
      c(
        "{.code estimator = \"expected\"} cannot be used with a component
         finalized from a reserve.",
        "x" = "{cli::qty(length(settled))}Frame{?s} {.val {settled}}
               {?has/have} weights adjusted at finalization.",
        "i" = "The estimator combines inverse inclusion probabilities
               harmonically, and a weight adjusted at finalization is a random
               quantity, not an inverse inclusion probability.",
        "i" = "Use {.code estimator = \"constant\"}, whose factors apply to
               components that are each unbiased for their domain."
      ),
      class = "samplyr_error_survey_weight_contract",
      call = call
    )
  }

  if (is_null(attr(x, "overlaps"))) {
    abort_samplyr(
      c(
        "{.code estimator = \"expected\"} requires the inclusion probability or
         expected number of hits of each unit in every frame.",
        "i" = "The weight of a unit is one over the sum of these values over
               the frames that contain it, and membership alone does not give
               them.",
        "i" = "Declare them on the stack:
               {.code stack_frames(..., overlaps = declared_overlaps(frame =
               \"column\", ..., scale = \"probabilities\"))}."
      ),
      class = "samplyr_error_survey_multiframe_overlaps",
      call = call
    )
  }

  check_register_status(attr(x, "overlaps"), names(x), call = call)

  if (!is_null(theta)) {
    abort_samplyr(
      c(
        "{.arg theta} has no meaning for {.code estimator = \"expected\"}.",
        "i" = "That estimator computes the whole weight of a unit from its
               inclusion probabilities in the frames that contain it, so there
               is no share to split.",
        "i" = "{.arg theta} applies to {.code estimator = \"constant\"}. survey
               would ignore it here without a warning."
      ),
      class = "samplyr_error_survey_multiframe_theta",
      call = call
    )
  }
  invisible(NULL)
}

#' Stop with an error for expected weights from a register not checked unit
#' by unit
#'
#' The status of each frame is the result of `check_register_record()`,
#' stored by `exante_overlaps()`. Only an exact register matches every key
#' to its value, and a register whose values use no column has nothing to
#' match. Resolved overlaps without a status for a frame are rejected too.
#' @noRd
check_register_status <- function(overlaps, frames, call = caller_env()) {
  if (!is_resolved_overlaps(overlaps)) {
    return(invisible(NULL))
  }
  status <- overlaps$register_status
  status <- if (is.character(status)) unname(status[frames]) else NULL
  status <- status %||% rep(NA_character_, length(frames))
  unverified <- frames[status %in% "unverified"]
  unchecked <- frames[status %in% "unchecked"]
  unrecorded <- frames[
    !status %in% c("exact", "chances", "unverified", "unchecked")
  ]
  if (length(unverified) + length(unchecked) + length(unrecorded) == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.code estimator = \"expected\"} requires registers checked unit by unit
       against the frames the samples were drawn from.",
      if (length(unverified) > 0L) {
        c(
          "x" = "The register{?s} of {.val {unverified}} {?is/are} not the
                 frame used by {.fn execute}, row for row and column for
                 column."
        )
      },
      if (length(unchecked) > 0L) {
        c(
          "x" = "{.val {unchecked}} {?has/have} no usable frame digest to check
                 {cli::qty(length(unchecked))}{?its/their} register against."
        )
      },
      if (length(unrecorded) > 0L) {
        c(
          "x" = "The stack has no record of the register check for {.val
                 {unrecorded}}."
        )
      },
      "i" = "The estimator uses the inclusion probability of every unit,
             selected or not. Weights and probabilities that match as sets
             cannot show that two units not selected did not exchange
             probabilities, which would change the estimate.",
      if (length(unverified) > 0L) {
        c(
          "i" = "Pass the frame used by {.fn execute} for {.val {unverified}}
                 to {.fn exante_overlaps}, unchanged, and stack the components
                 again."
        )
      },
      if (length(unchecked) > 0L) {
        c(
          "i" = "For {.val {unchecked}}, add the probabilities of every frame
                 as columns of every component and declare them together with
                 {.fn declared_overlaps}."
        )
      },
      if (length(unrecorded) > 0L) {
        c(
          "i" = "Stack the components again with {.fn exante_overlaps}, which
                 records the check."
        )
      }
    ),
    class = "samplyr_error_register_unverified",
    call = call
  )
}

#' The row of the stack component for each row a component exports
#'
#' The export of a component can add rows, such as the ineligible units of
#' a finalized reserve, which have no `.sample_id` and map to `NA`. A
#' component with shared weights exports its target rows, one for each row,
#' without it.
#' @param designs The exported components, named by frame, or `NULL` for
#'   the rows of the components.
#' @noRd
frame_stack_rows_of <- function(x, designs = NULL) {
  stats::setNames(
    lapply(names(x), function(nm) {
      ids <- designs[[nm]]$variables$.sample_id
      if (is_null(ids)) {
        return(seq_len(nrow(x[[nm]])))
      }
      match(ids, x[[nm]]$.sample_id)
    }),
    names(x)
  )
}

#' The declared overlaps as weights, one matrix per exported component
#'
#' Zero marks a frame that does not contain the unit, which the formula of
#' survey reads as absent and removes. A member with probability zero in a
#' frame is also zero, and adds nothing to the sum of the unit. No exported
#' row is added here, because finalized reserves, the only components that
#' add rows, are rejected under this estimator.
#' @noRd
multiframe_overlap_weights <- function(x, designs = NULL) {
  rows_of <- frame_stack_rows_of(x, designs)
  stats::setNames(
    lapply(names(x), function(nm) {
      probabilities <- frame_component_overlaps(x, nm)[
        rows_of[[nm]],
        ,
        drop = FALSE
      ]
      ifelse(probabilities > 0, 1 / probabilities, 0)
    }),
    names(x)
  )
}

#' One membership matrix per exported component, in the order the frames are
#' stacked
#'
#' survey reads the column of the *other* frame by position in the designs
#' list, so these columns follow the order of the stack and not the order of
#' the membership mapping. A wrong order gives a wrong number and no error.
#' A row added by the export belongs to its frame only, unless it represents
#' a unit excluded at the finalization of a reserve, which keeps the
#' membership of that unit.
#' @noRd
multiframe_overlaps <- function(x, designs = NULL) {
  membership <- attr(x, "membership")
  rows_of <- frame_stack_rows_of(x, designs)
  stats::setNames(
    lapply(names(x), function(nm) {
      member <- frame_component_membership(x[[nm]], membership)[
        rows_of[[nm]],
        ,
        drop = FALSE
      ]
      added <- is.na(rows_of[[nm]])
      member[added, ] <- FALSE
      member[added, nm] <- TRUE
      units <- if (!is_null(designs)) {
        reserve_added_membership(x, nm, designs[[nm]])
      }
      if (!is_null(units)) {
        held <- !is.na(units[, 1L])
        member[held, ] <- units[held, ]
      }
      matrix(
        as.numeric(member),
        nrow = nrow(member),
        ncol = length(membership),
        dimnames = list(NULL, names(membership))
      )
    }),
    names(x)
  )
}

#' Coverage over the union of the components with a link record
#'
#' A stack with no shared component has no link structure and so nothing to
#' report. Otherwise the orphan clusters of the components are intersected
#' when every component records them under the same `cluster_digest`. A
#' missing record gives `"unknown"`, and different digests give
#' `"incompatible"`.
#' @noRd
stack_share_coverage <- function(x) {
  records <- lapply(x, function(component) {
    attr(component, "metadata")$weight_share
  })
  if (all(vapply(records, is_null, logical(1)))) {
    return(list(status = "not_applicable", clusters = NULL))
  }
  # A direct component has no link-based orphan information.
  union_share_coverage(records)
}

#' The argument of the export of a component that a stack does not accept
#' @noRd
check_multiframe_rep_dots <- function(dots, call = caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  if ("mse" %in% nms) {
    abort_samplyr(
      c(
        "{.arg mse} is not accepted for a stack of frames.",
        "i" = "Each block of replicate columns is centered at the full combined
               estimate, so the contributions of the frames add up.",
        "i" = "Mean-centering would center at the mean over every column and
               mix the blocks together."
      ),
      class = "samplyr_error_survey_multiframe_argument",
      call = call
    )
  }

  check_forwarded_args(
    dots,
    owned = c("estimator", "theta", "type", "systematic_variance"),
    accepted = setdiff(svrepdesign_accepted_args, "mse"),
    derived = svrepdesign_derived_args,
    forwarded_to = "survey::as.svrepdesign",
    call = call
  )
}

#' @noRd
check_multiframe_rep_support <- function(x, fn_name, call = caller_env()) {
  # Identify a two-phase component before its export stops with an error.
  twophase <- names(x)[vapply(
    x,
    function(component) {
      survey_phase_info(component)$is_twophase
    },
    logical(1)
  )]
  if (length(twophase) > 0) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} cannot export a stack that contains a two-phase component.",
        "x" = "{cli::qty(length(twophase))}Frame{?s} {.val {twophase}}
               {?is/are} two-phase.",
        "i" = "Export the two-phase component alone with {.fn as_svydesign}."
      ),
      class = "samplyr_error_svrep_twophase_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' The share of the weight of each unit attributed to its frame
#'
#' One vector per component, in stack order. In the multiplicity form, the
#' number of frames that contain a unit is read from the membership matrix, so
#' it requires no argument and is defined for any number of frames.
#' @noRd
multiframe_compositing_factors <- function(
  x,
  theta,
  estimator = "constant",
  call = caller_env()
) {
  membership <- attr(x, "membership")

  if (identical(estimator, "expected")) {
    # Replicate the fixed factor left after removing the design weight.
    return(stats::setNames(
      lapply(names(x), function(nm) {
        probabilities <- frame_component_overlaps(x, nm)
        1 / rowSums(probabilities) / x[[nm]][[".weight"]]
      }),
      names(x)
    ))
  }

  if (is_null(theta)) {
    return(lapply(x, function(component) {
      compositing_factors_of(
        frame_component_membership(component, membership),
        1L,
        NULL
      )
    }))
  }

  validate_multiframe_theta(theta, call = call)
  if (length(x) != 2L) {
    abort_samplyr(
      c(
        "A single {.arg theta} applies to two frames only.",
        "x" = "This stack has {length(x)}.",
        "i" = "With more than two frames, the factors are defined per domain,
               up to {.code 2^K - 1} of them, each summing to one over the
               frames of its domain, and one number does not define them.",
        "i" = "Use {.code theta = NULL} for the multiplicity estimator, which
               is defined for any number of frames."
      ),
      class = "samplyr_error_survey_multiframe_theta",
      call = call
    )
  }

  out <- lapply(seq_along(x), function(q) {
    compositing_factors_of(
      frame_component_membership(x[[q]], membership),
      q,
      theta
    )
  })
  names(out) <- names(x)
  out
}

#' The constant estimator's factors for the rows of a membership matrix
#'
#' The multiplicity form when `theta` is `NULL`, otherwise frame `q`'s share
#' of an overlapping unit.
#' @noRd
compositing_factors_of <- function(m, q, theta) {
  if (is_null(theta)) {
    return(1 / rowSums(m))
  }
  ifelse(rowSums(m) > 1, c(theta, 1 - theta)[[q]], 1)
}

#' The membership of the units represented by the rows added for a
#' finalized component
#'
#' The export of a finalized reserve adds rows for the attempted units
#' excluded from the sample, and the finalization records those units with
#' their columns. `NULL` for a component whose export added no such row.
#' Otherwise a logical matrix with one row per exported row, `NA` on the
#' rows of the sample. A recorded unit without a membership column, which
#' was joined to the sample after finalization, is rejected, because its
#' compositing factor is unknown.
#' @noRd
reserve_added_membership <- function(x, nm, component, call = caller_env()) {
  index <- attr(component, "samplyr_reserve_units")
  if (is_null(index) || all(is.na(index))) {
    return(NULL)
  }
  membership <- attr(x, "membership")
  if (any(index %in% 0L)) {
    abort_samplyr(
      c(
        "The finalized reserve of frame {.val {nm}} estimates ineligible units
         that no field record identifies.",
        "x" = "A pool whose attempted units all had unknown eligibility has its
               estimated ineligible units in a separate row, and their
               membership in the other frames is unknown, so their compositing
               factor cannot be computed.",
        "i" = "Export the component alone, or finalize the pool with the
               eligibility of at least one of its units."
      ),
      class = "samplyr_error_stack_frames_membership",
      call = call
    )
  }
  units <- sample_reserve_settlement(x[[nm]])$units$rows
  held <- !is.na(index)
  absent <- setdiff(unname(membership), names(units))
  m <- if (length(absent) == 0L) {
    frame_component_membership(units[index[held], , drop = FALSE], membership)
  }
  if (length(absent) > 0L || anyNA(m)) {
    missing <- c(absent, if (!is_null(m)) colnames(m)[apply(m, 2L, anyNA)])
    abort_samplyr(
      c(
        "The finalized reserve of frame {.val {nm}} removes units whose
         membership is not recorded.",
        "x" = "No value of {.val {missing}} was recorded at finalization for
               the removed ineligible units and nonrespondents.",
        "i" = "The export composites the row of each such unit with the
               membership of that unit. Add the membership columns to the list
               before finalizing it."
      ),
      class = "samplyr_error_stack_frames_membership_missing",
      call = call
    )
  }
  out <- matrix(
    NA,
    length(index),
    length(membership),
    dimnames = list(NULL, names(membership))
  )
  out[held, ] <- m
  out
}

#' What the pseudo-maximum-likelihood estimator requires of a stack
#'
#' Two frames of known size, here the number of units of the frame recorded
#' in the digest of each component, and the three domains observed: units
#' of each frame only and units of both, in both samples.
#' @noRd
check_multiframe_pml <- function(x, theta, call = caller_env()) {
  refuse <- function(
    why,
    class = "samplyr_error_survey_multiframe_unsupported"
  ) {
    abort_samplyr(
      c("{.code estimator = \"pml\"} does not support this stack.", "x" = why),
      class = class,
      call = call
    )
  }
  if (length(x) != 2L) {
    refuse("It has {length(x)} frames, and the estimator is defined for two.")
  }
  if (!is_null(theta)) {
    validate_multiframe_theta(theta, call = call)
  }
  for (nm in names(x)) {
    component <- x[[nm]]
    if (
      identical(sample_weight_contract(component), "shared") ||
        !is_null(sample_reserve_settlement(component))
    ) {
      refuse(
        paste0(
          "Frame ",
          cli_literal(nm),
          " has shared weights or weights adjusted at the",
          " finalization of a reserve, which are not the inverse inclusion",
          " probabilities that the estimator adjusts."
        ),
        "samplyr_error_survey_weight_contract"
      )
    }
  }
  spec <- multiframe_pml_spec(x, theta, call = call)
  for (q in seq_along(x)) {
    overlap <- spec$overlap[[q]]
    if (!any(overlap) || all(overlap)) {
      refuse(paste0(
        "The sample of frame ",
        cli_literal(names(x)[[q]]),
        " has ",
        if (any(overlap)) {
          "no unit outside the other frame"
        } else {
          "no unit of the other frame"
        },
        ", and the estimator requires both kinds of units in each sample."
      ))
    }
  }
  invisible(NULL)
}

#' The overlap flags, frame sizes and factor of a pseudo-ML export
#' @noRd
multiframe_pml_spec <- function(x, theta, call = caller_env()) {
  membership <- attr(x, "membership")
  list(
    overlap = lapply(x, function(component) {
      rowSums(frame_component_membership(component, membership)) > 1
    }),
    sizes = vapply(
      names(x),
      function(nm) {
        multiframe_frame_size(x[[nm]], nm, call = call)
      },
      numeric(1)
    ),
    theta = theta
  )
}

#' The number of units in a component's frame, from its digest
#'
#' A single stage of elements records the size of each of its pools. A
#' frame of clusters records its clusters, not the units below them, so
#' its size in final units is not known here.
#' @noRd
multiframe_frame_size <- function(component, nm, call = caller_env()) {
  digest <- read_frame_digest(component)
  stages <- get_stages_executed(component)
  stage <- if (!is_null(digest) && length(stages) == 1L) {
    Filter(function(s) identical(s$stage_id, stages), digest$stages)
  }
  pools <- if (
    length(stage) == 1L &&
      identical(stage[[1]]$unit_level, "element")
  ) {
    stage[[1]]$pools
  }
  if (is_null(pools) || is_null(pools$N) || anyNA(pools$N)) {
    abort_samplyr(
      c(
        "{.code estimator = \"pml\"} requires the size of frame {.val {nm}}.",
        "x" = "The size is read from the frame digest of a sample drawn in one
               stage of elements, which this component does not have.",
        "i" = "Use {.code estimator = \"constant\"}, which requires no frame
               size."
      ),
      class = "samplyr_error_survey_multiframe_sizes",
      call = call
    )
  }
  sum(pools$N)
}

#' Pseudo-maximum-likelihood weights, column by column
#'
#' Each frame's weights are first scaled to sum to the frame's size, the
#' ratio weights w'_i = N_A w_i / sum_{s_A} w_j of Skinner and Rao (1996,
#' sec. 3). With the domain sizes these give in a column, N_a and N_ab^A
#' from frame A and N_b and N_ab^B from frame B, the overlap size is the
#' smaller root x of
#'   (theta / N_B + (1 - theta) / N_A) x^2
#'     - (1 + theta N_ab^A / N_B + (1 - theta) N_ab^B / N_A) x
#'     + theta N_ab^A + (1 - theta) N_ab^B = 0,
#' and the ratio weights are scaled by (N_A - x) / N_a outside the overlap
#' and by x theta / (theta N_ab^A + (1 - theta) N_ab^B) inside it in frame
#' A, with N_B, N_b and 1 - theta in frame B (Lohr 2009, eq. 6). Since N_ab^A
#' < N_A and N_ab^B < N_B, the root lies strictly below both frame sizes for
#' theta inside (0, 1). At theta = 0 it is min(N_A, N_ab^B), and at theta = 1
#' min(N_B, N_ab^A).
#' @param w Weights, one row per stacked row and one column per replicate.
#' @param frame,overlap The frame (1 or 2) and the overlap flag of each row.
#' @param sizes The two frame sizes.
#' @noRd
multiframe_pml_weights <- function(w, frame, overlap, sizes, theta) {
  parts <- multiframe_pml_factors(w, frame, overlap, sizes, theta)
  for (part in names(parts$rows)) {
    r <- which(parts$rows[[part]])
    w[r, ] <- w[r, , drop = FALSE] * rep(parts$factor[[part]], each = length(r))
  }
  w
}

#' The rows of each domain and its size in each column, on ratio weights
#'
#' `scale` contains, for each frame, the factor of each column that brings
#' the weights of the frame to its size. A column whose frame weights total
#' zero keeps zero sizes, which the domain check rejects.
#' @noRd
multiframe_pml_counts <- function(w, frame, overlap, sizes) {
  rows <- list(
    a = frame == 1L & !overlap,
    ab_a = frame == 1L & overlap,
    b = frame == 2L & !overlap,
    ab_b = frame == 2L & overlap
  )
  raw <- lapply(rows, function(r) colSums(w[r, , drop = FALSE]))
  to_size <- function(size, total) ifelse(total > 0, size / total, 0)
  scale <- list(
    to_size(sizes[[1]], raw$a + raw$ab_a),
    to_size(sizes[[2]], raw$b + raw$ab_b)
  )
  n <- list(
    a = raw$a * scale[[1]],
    ab_a = raw$ab_a * scale[[1]],
    b = raw$b * scale[[2]],
    ab_b = raw$ab_b * scale[[2]]
  )
  list(rows = rows, n = n, scale = scale)
}

#' The rows of each domain and the factor of each column for its weights
#'
#' The factors apply to the weights as given, so each converts the scale of
#' its frame to the ratio weights.
#' @noRd
multiframe_pml_factors <- function(w, frame, overlap, sizes, theta) {
  counts <- multiframe_pml_counts(w, frame, overlap, sizes)
  n <- counts$n
  scale <- counts$scale
  quad <- theta / sizes[[2]] + (1 - theta) / sizes[[1]]
  linear <- 1 + theta * n$ab_a / sizes[[2]] + (1 - theta) * n$ab_b / sizes[[1]]
  mixed <- theta * n$ab_a + (1 - theta) * n$ab_b
  x <- (linear - sqrt(pmax(linear^2 - 4 * quad * mixed, 0))) / (2 * quad)
  factor <- list(
    a = scale[[1]] * (sizes[[1]] - x) / n$a,
    ab_a = scale[[1]] * x * theta / mixed,
    b = scale[[2]] * (sizes[[2]] - x) / n$b,
    ab_b = scale[[2]] * x * (1 - theta) / mixed
  )
  list(rows = counts$rows, factor = factor)
}

#' Stop with an error for a sample whose pseudo-ML weights are not all
#' positive
#'
#' On ratio weights the root stays below both frame sizes for theta inside
#' (0, 1). At theta = 0 it can equal N_A, which gives no weight to the units
#' of frame A only, and at theta = 1 likewise for frame B.
#' @noRd
check_pml_positive <- function(
  weights,
  repweights,
  frame,
  overlap,
  sizes,
  theta,
  call = caller_env()
) {
  alone <- function(w) {
    f <- multiframe_pml_factors(w, frame, overlap, sizes, theta)$factor
    !(is.finite(f$a) & f$a > 0 & is.finite(f$b) & f$b > 0)
  }
  full <- any(alone(matrix(weights, ncol = 1L)))
  n_cols <- sum(alone(repweights))
  if (!full && n_cols == 0L) {
    return(invisible(NULL))
  }
  where <- if (full) {
    "the full sample"
  } else {
    cli::format_inline("{n_cols} replicate{?s}")
  }
  abort_samplyr(
    c(
      "{.code estimator = \"pml\"} gives weights at or below zero on this
       sample.",
      "x" = "In {where}, the estimated overlap reaches the size of a frame,
             which can happen with a {.arg theta} of 0 or 1.",
      "i" = "{.code estimator = \"constant\"} composites the weights without
             estimating the overlap size."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Stop with an error for replicates with an empty domain of the pseudo-ML
#' estimator
#'
#' The estimator divides the weights of each domain by its estimated total,
#' computed again in every replicate, so a replicate column in which one
#' frame only or the overlap totals zero gives no weight.
#' @noRd
check_pml_replicate_domains <- function(
  w,
  frame,
  overlap,
  theta,
  frames,
  type,
  call = caller_env()
) {
  total <- function(r) colSums(w[r, , drop = FALSE])
  empty <- list(
    alone_1 = total(frame == 1L & !overlap) <= 0,
    alone_2 = total(frame == 2L & !overlap) <= 0,
    overlap = theta *
      total(frame == 1L & overlap) +
      (1 - theta) * total(frame == 2L & overlap) <=
      0
  )
  hit <- vapply(empty, any, logical(1))
  if (!any(hit)) {
    return(invisible(NULL))
  }
  domain <- c(
    alone_1 = paste0("units of frame ", frames[[1]], " alone"),
    alone_2 = paste0("units of frame ", frames[[2]], " alone"),
    overlap = "units of both frames"
  )[[names(hit)[hit][[1]]]]
  n_cols <- sum(Reduce(`|`, empty))
  abort_samplyr(
    c(
      "{.code estimator = \"pml\"} cannot use these {.val {type}} replicates.",
      "x" = "{n_cols} replicate{?s} {?has/have} no {domain}, and the estimator
             divides by the total of that domain in every replicate.",
      "i" = "With more sampled units in each domain, or samples stratified by
             the domain, every replicate has units of each domain."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' The factor that minimizes the variance of the estimated overlap size
#'
#' theta_P = N_a N_B v(N_ab^B) / (N_a N_B v(N_ab^B) + N_b N_A v(N_ab^A))
#' (Skinner and Rao 1996; Lohr 2009, eq. 7), with the domain sizes from the
#' ratio weights and their variances from each frame's own replicate
#' columns. Two frames that estimate their overlap without variance share it
#' equally.
#' @noRd
multiframe_pml_theta <- function(
  repweights,
  weights,
  frame,
  overlap,
  sizes,
  rscales,
  column_frame
) {
  full <- multiframe_pml_counts(
    matrix(weights, ncol = 1L),
    frame,
    overlap,
    sizes
  )$n
  variance <- vapply(
    1:2,
    function(q) {
      cols <- column_frame == q
      domain <- c("ab_a", "ab_b")[[q]]
      counts <- multiframe_pml_counts(
        repweights[, cols, drop = FALSE],
        frame,
        overlap,
        sizes
      )$n
      sum(rscales[cols] * (counts[[domain]] - full[[domain]])^2)
    },
    numeric(1)
  )
  alone <- c(full$a, full$b)
  a_part <- alone[[1]] * sizes[[2]] * variance[[2]]
  b_part <- alone[[2]] * sizes[[1]] * variance[[1]]
  if (a_part + b_part <= 0) 0.5 else a_part / (a_part + b_part)
}

#' One replicate system per frame, combined in blocks
#'
#' In a column of frame `q` only frame `q` varies, and every other frame is
#' set to its full-sample composited weight. The squared deviation of a
#' column is therefore that of frame `q`, and the combined variance is the
#' sum over frames of the variance of each frame. That is the variance of
#' independent selections from the frames.
#'
#' The `scale` of each component is folded into its `rscales`, and the
#' combined design has `scale = 1`. Both are kept: a jackknife keeps `scale`
#' at one and puts its factors in `rscales`, whereas a bootstrap does the
#' opposite, so keeping only one of them is correct for one method and wrong
#' for the other.
#' @noRd
combine_frame_replicates <- function(
  x,
  components,
  factors,
  added = NULL,
  pml = NULL,
  compress = TRUE,
  call = caller_env()
) {
  frames <- names(x)
  rows_of <- frame_stack_rows_of(x, components)
  sizes <- vapply(rows_of, length, integer(1))
  factors <- stats::setNames(
    lapply(frames, function(nm) {
      f <- factors[[nm]][rows_of[[nm]]]
      new <- is.na(rows_of[[nm]])
      # A row for a unit excluded at finalization gets the factor of that
      # unit, and any other added row the factor of its frame.
      own <- added[[nm]][new] %||% rep(NA_real_, sum(new))
      f[new] <- ifelse(is.na(own), 1, own)
      f
    }),
    frames
  )
  analysis <- lapply(frames, function(nm) {
    stats::weights(components[[nm]], type = "analysis") * factors[[nm]]
  })
  base <- lapply(frames, function(nm) {
    stats::weights(components[[nm]], type = "sampling") * factors[[nm]]
  })
  widths <- vapply(analysis, ncol, integer(1))

  weights_vec <- unlist(base, use.names = FALSE)
  row_start <- cumsum(c(0L, sizes))
  col_start <- cumsum(c(0L, widths))
  repweights <- matrix(0, nrow = sum(sizes), ncol = sum(widths))
  for (q in seq_along(frames)) {
    cols <- col_start[[q]] + seq_len(widths[[q]])
    for (p in seq_along(frames)) {
      rows <- row_start[[p]] + seq_len(sizes[[p]])
      # Off the diagonal the base weights recycle down every column, which
      # fills the block without building it as a matrix first.
      repweights[rows, cols] <- if (identical(p, q)) {
        analysis[[q]]
      } else {
        base[[p]]
      }
    }
  }

  rscales <- unlist(
    lapply(frames, function(nm) {
      components[[nm]]$scale * components[[nm]]$rscales
    }),
    use.names = FALSE
  )
  if (!is_null(pml)) {
    overlap <- unlist(
      lapply(frames, function(nm) {
        pml$overlap[[nm]][rows_of[[nm]]]
      }),
      use.names = FALSE
    )
    frame <- rep(seq_along(frames), sizes)
    theta <- pml$theta %||%
      multiframe_pml_theta(
        repweights,
        weights_vec,
        frame,
        overlap,
        pml$sizes,
        rscales,
        rep(seq_along(frames), widths)
      )
    check_pml_replicate_domains(
      repweights,
      frame,
      overlap,
      theta,
      frames,
      pml$type,
      call = call
    )
    check_pml_positive(
      weights_vec,
      repweights,
      frame,
      overlap,
      pml$sizes,
      theta,
      call = call
    )
    repweights <- multiframe_pml_weights(
      repweights,
      frame,
      overlap,
      pml$sizes,
      theta
    )
    weights_vec <- drop(multiframe_pml_weights(
      matrix(weights_vec, ncol = 1L),
      frame,
      overlap,
      pml$sizes,
      theta
    ))
  }
  variables <- frame_stack_export_variables(x, components, rows_of)
  variables[[".weight"]] <- weights_vec

  result <- survey::svrepdesign(
    data = variables,
    repweights = repweights,
    weights = weights_vec,
    # Blocks already contain full analysis weights.
    combined.weights = TRUE,
    type = "other",
    scale = 1,
    rscales = rscales,
    mse = TRUE
  )
  result <- compress_replicate_weights(result, compress)

  systematic <- lapply(components, attr, which = "samplyr_systematic_variance")
  if (any(!vapply(systematic, is_null, logical(1)))) {
    attr(result, "samplyr_systematic_variance") <- systematic
  }
  shared <- lapply(components, attr, which = "samplyr_weight_share")
  if (any(!vapply(shared, is_null, logical(1)))) {
    attr(result, "samplyr_weight_share") <- shared
  }
  attr(result, "samplyr_frame_stack") <- list(
    frames = frames,
    replicates = stats::setNames(widths, frames)
  )
  if (!is_null(pml)) {
    attr(result, "samplyr_frame_stack")$theta <- theta
    attr(result, "samplyr_frame_stack")$sizes <- pml$sizes
  }
  attr(result, "samplyr_overlap_expectation_quality") <- attr(
    x,
    "overlaps"
  )$expectation_quality
  result
}

#' The rows of the stack in the order of the export of its components
#'
#' A zero row added by a component belongs to its frame only, and keeps the
#' columns of its export. A row that represents a unit excluded at the
#' finalization of a reserve gets the key, membership and declared overlaps
#' of that unit instead.
#' @noRd
frame_stack_export_variables <- function(x, components, rows_of) {
  whole <- as.data.frame(x)
  identity <- vapply(
    names(x),
    function(nm) {
      identical(rows_of[[nm]], seq_len(nrow(x[[nm]])))
    },
    logical(1)
  )
  if (all(identity)) {
    return(whole)
  }
  membership <- attr(x, "membership")
  start <- cumsum(c(0L, vapply(x, nrow, integer(1))))
  blocks <- lapply(seq_along(x), function(q) {
    nm <- names(x)[[q]]
    idx <- rows_of[[nm]]
    block <- whole[start[[q]] + idx, , drop = FALSE]
    zero <- is.na(idx)
    if (!any(zero)) {
      return(block)
    }
    exported <- components[[nm]]$variables[zero, , drop = FALSE]
    for (col in intersect(names(exported), names(block))) {
      value <- tryCatch(
        vctrs::vec_cast(exported[[col]], block[[col]]),
        error = function(e) NULL
      )
      if (!is_null(value)) {
        block[[col]] <- vctrs::vec_assign(block[[col]], zero, value)
      }
    }
    own <- matrix(
      FALSE,
      sum(zero),
      length(membership),
      dimnames = list(NULL, names(membership))
    )
    own[, nm] <- TRUE
    # A row for a unit excluded at finalization gets the key, membership and
    # declared overlaps of that unit, and no other column of it.
    index <- attr(components[[nm]], "samplyr_reserve_units")[zero]
    held <- !is.na(index %||% rep(NA, sum(zero))) & !index %in% 0L
    if (any(held)) {
      units <- sample_reserve_settlement(x[[nm]])$units$rows
      cols <- intersect(
        c(
          attr(x, "key"),
          unname(membership),
          unlist(attr(x, "overlaps")$cols, use.names = FALSE)
        ),
        intersect(names(units), names(block))
      )
      at <- which(zero)[held]
      for (col in cols) {
        block[[col]][at] <- vctrs::vec_cast(
          units[[col]][index[held]],
          block[[col]]
        )
      }
      own[held, ] <- frame_component_membership(
        units[index[held], , drop = FALSE],
        membership
      )
    }
    for (f in names(membership)) {
      block[[membership[[f]]]][zero] <- own[, f]
    }
    block$.frame[zero] <- nm
    block$.domain[zero] <- frame_domain_labels(own)
    block
  })
  out <- vctrs::vec_rbind(!!!blocks)
  rownames(out) <- NULL
  out
}

#' Export overlapping frames to survey's dual-frame estimator
#'
#' @description
#' `as_svydesign()` exports a [stack_frames()] collection of two frames to
#' `survey::multiframe()`, which combines the frames in one estimator. Each
#' component is first exported with [as_svydesign()], so it keeps its strata,
#' clusters and variance treatment, and the compositing factors are applied to
#' these designs.
#'
#' @details
#' # The compositing factor
#'
#' `theta` is the constant factor of Hartley (1962). A unit in both frames
#' has the factor `theta` in the first frame and `1 - theta` in the second.
#' The factors of an overlap unit sum to 1 across the two frames. For each
#' selected unit, the factor of its frame multiplies its sampling weight. A
#' unit in one frame only keeps its full weight. Lohr (2021)
#' reviews these estimators.
#'
#' `theta` applies to the first frame of the stack. With the components in
#' the reverse order, the same estimator requires `1 - theta`, so only
#' `theta = 0.5` does not depend on the order of the components.
#'
#' `theta = NULL` gives the multiplicity estimator (Mecatti 2007). The factor of
#' a unit is one over the number of frames that contain it, and it multiplies
#' the sampling weight of the unit in the frame that selected it. For two frames
#' this is `theta = 0.5`, and `as_svydesign()` passes that value to survey. The
#' default of `survey::multiframe()` for `theta = NULL` is different: the ratio
#' of the mean sampling weights of the frames, which depends on the sample.
#'
#' # Stacks and components not exported
#'
#' `survey::multiframe()` accepts two frames, so the export of a stack of
#' more frames stops with an error. [stack_frames()] accepts any number of
#' frames, and [as_svrepdesign()] exports them.
#'
#' The export also stops with an error on the following components.
#'
#' - A two-phase component is not exported. [as_svydesign()] exports it with
#'   `survey::twophase()`, and `survey::multiframe()` accepts only designs
#'   built by `survey::svydesign()`.
#' - A component drawn in several stages is not exported.
#'   `survey::multiframe()` requires one selection probability per stage,
#'   and the export has one for the whole design.
#' - A component exported as drawn with replacement is not exported, such as
#'   a draw by `srswr`, a PPS draw with replacement or minimum replacement,
#'   or a finalized reserve. `survey::multiframe()` computes the variance of
#'   each frame as for a draw without replacement, which understates it.
#' - A component drawn with unequal probabilities without replacement, such
#'   as `pps_brewer` or `pps_systematic`, is not exported.
#'   `survey::multiframe()` treats it as drawn with equal probabilities, and
#'   the variance can then be negative. A Poisson component keeps its
#'   variance.
#' - A component with a single sampled unit in a stratum, not selected with
#'   certainty, is not exported. `survey::multiframe()` does not center the
#'   value of that unit, and the variance is usually too large.
#' - A component whose weights were shared from another population with
#'   [share_weights()] is not exported. `survey::multiframe()` requires one
#'   selection probability per row.
#'
#' [as_svrepdesign()] can export a stack with components drawn in several
#' stages, with replacement, with unequal probabilities or with shared weights,
#' when its `type` can replicate each component. Each block uses the variance
#' treatment of the replicate design of its component. It does not export a
#' two-phase component either.
#'
#' # The expected estimator
#'
#' `estimator = "expected"` requires the inclusion probability of each unit in
#' every frame, including the frames it was not selected from, as declared by
#' the `overlaps` argument of [stack_frames()]. The composited weight is one
#' over the sum of these probabilities and does not depend on the design
#' weight. A frame drawn with replacement, whose values are expected hits, is
#' not exported here, and [as_svrepdesign()] exports it. With overlaps
#' resolved by [exante_overlaps()], both exports stop with an error when a
#' register was not checked unit by unit against the frame of its component.
#'
#' The estimator of Bankier (1986) is a different estimator. It counts each
#' unit once, with a weight of one over its probability of selection in at
#' least one frame.
#'
#' `as_svydesign()` passes the overlaps to survey as weights, never as
#' probabilities, whichever scale was declared. `survey::multiframe()` infers
#' the scale from the values, and treats a matrix as weights when no non-zero
#' entry of some frame is below one. Probabilities would be read as weights
#' when a frame is a census or its overlapping units are selected with
#' certainty. Weights are at least one, so they are always read correctly.
#'
#' The estimator combines inverse inclusion probabilities harmonically. A
#' component whose weights were shared from another population, or adjusted
#' when a reserve was finalized, has weights that are random variables and not
#' inverse inclusion probabilities, so the export stops with an error.
#'
#' # Means of a variable with missing values
#'
#' Use the design returned by [as_svrepdesign()] for the mean of the observed
#' values. With `svymean(..., na.rm = TRUE)` on the design returned by
#' [as_svydesign()], the denominator also includes the rows with a missing
#' value. `svytotal(..., na.rm = TRUE)` gives the total of the observed values
#' on both.
#'
#' @param x A `frame_stack` from [stack_frames()].
#' @param ... Passed to `survey::svydesign()` for every component. `pps` is
#'   not accepted, because a joint-probability matrix describes one component.
#' @param estimator `"constant"`, the default, is the estimator of Hartley
#'   (1962), with a fixed share of the weight of an overlapping unit through
#'   each frame. `"expected"` is the single-frame estimator of Kalton and
#'   Anderson (1986). It keeps a unit once for each selection, with a weight
#'   of one over the sum of its inclusion probabilities in the frames that
#'   contain it, and requires the `overlaps` declared on the stack.
#' @param theta The compositing factor of the overlapping units of the first
#'   frame, a single number in `[0, 1]`. `NULL`, the default, gives the
#'   multiplicity estimator. `theta` applies to `estimator = "constant"` and
#'   must be `NULL` with `"expected"`.
#' @param nest,systematic_variance Passed to [as_svydesign()] for every
#'   component.
#'
#' @return A `dualframe` object from the survey package, for use with
#'   `survey::svytotal()`, `svymean()`, `svyglm()` and related functions.
#'
#' @references
#' Bankier, M. D. (1986). Estimators based on several stratified samples
#' with applications to multiple frame surveys. *Journal of the American
#' Statistical Association*, 81(396), 1074-1079.
#'
#' Hartley, H. O. (1962). Multiple frame surveys. *Proceedings of the Social
#' Statistics Section, American Statistical Association*, 203-206.
#'
#' Kalton, G. and Anderson, D. W. (1986). Sampling rare populations.
#' *Journal of the Royal Statistical Society, Series A*, 149(1), 65-82.
#'
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' Mecatti, F. (2007). A single frame multiplicity estimator for multiple
#' frame surveys. *Survey Methodology*, 33(2), 151-157.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' set.seed(1)
#' population <- data.frame(
#'   person_id = 1:200,
#'   spend = stats::rnorm(200, 100, 10),
#'   in_landline = rep(c(TRUE, FALSE), times = c(140, 60)),
#'   in_cell = rep(c(FALSE, TRUE), times = c(60, 140))
#' )
#'
#' frames <- stack_frames(
#'   landline = sampling_design() |>
#'     draw(n = 40) |>
#'     execute(population[population$in_landline, ], seed = 1),
#'   cell = sampling_design() |>
#'     draw(n = 50) |>
#'     execute(population[population$in_cell, ], seed = 2),
#'   membership = c(landline = "in_landline", cell = "in_cell"),
#'   key = person_id
#' )
#'
#' ## The multiplicity estimator
#' # An overlap unit counts half in each frame.
#' svy <- as_svydesign(frames)
#' survey::svytotal(~spend, svy)
#'
#' ## Hartley's estimator with a stated factor on the landline frame
#' survey::svytotal(~spend, as_svydesign(frames, theta = 0.74))
#'
#' @seealso [stack_frames()] for building the collection,
#'   [as_svydesign()] for the per-component export
#'
#' @family multiple frames
#' @export
as_svydesign.frame_stack <- function(
  x,
  ...,
  estimator = c("constant", "expected"),
  theta = NULL,
  nest = TRUE,
  systematic_variance = c("warn", "approximate", "error")
) {
  estimator <- with_error_class(
    rlang::arg_match(estimator),
    "samplyr_error_survey_argument"
  )
  systematic_variance <- with_error_class(
    rlang::arg_match(systematic_variance),
    "samplyr_error_survey_argument"
  )
  rlang::check_installed(
    "survey",
    version = "4.5",
    reason = "to convert a frame stack to a survey design object."
  )
  check_multiframe_dots(enquos(...))
  survey_validate_multiframe_support(x, "as_svydesign")
  check_stack_prn_coupling(x, "as_svydesign")
  check_stack_variance_strata(x, "as_svydesign")
  check_multiframe_estimator(x, estimator, theta, "as_svydesign")
  theta <- if (identical(estimator, "constant")) {
    resolve_multiframe_theta(theta)
  }

  designs <- stats::setNames(
    lapply(names(x), function(nm) {
      # A stratum with a single sampled unit is an error below.
      withCallingHandlers(
        do.call(
          as_svydesign,
          c(
            list(x[[nm]]),
            list(...),
            list(nest = nest, systematic_variance = systematic_variance)
          )
        ),
        samplyr_warning_lonely_psu = function(w) {
          rlang::cnd_muffle(w)
        }
      )
    }),
    names(x)
  )

  check_multiframe_component_stages(designs, names(x))
  check_multiframe_component_replacement(designs, names(x))
  check_multiframe_component_unequal(x, designs, names(x))
  check_multiframe_component_single(designs, names(x))
  result <- survey::multiframe(
    unname(designs),
    if (identical(estimator, "constant")) {
      unname(multiframe_overlaps(x, designs))
    } else {
      # Supply unambiguous overlap weights rather than probabilities.
      unname(multiframe_overlap_weights(x, designs))
    },
    estimator = estimator,
    theta = theta
  )
  attr(result, "samplyr_overlap_expectation_quality") <- attr(
    x,
    "overlaps"
  )$expectation_quality
  result
}

#' Export overlapping frames to a combined replicate-weight design
#'
#' @description
#' `as_svrepdesign()` exports a [stack_frames()] collection to one
#' `svyrep.design` whose replicate columns form one block per frame. In a
#' column of the block of frame `q`, only the weights of frame `q` vary, and
#' the other frames keep their full-sample weights. The combined variance is
#' then the sum of the contributions of the frames, as for independent
#' selections in each frame.
#'
#' Compared with [as_svydesign.frame_stack()], this export accepts any number
#' of frames, components drawn in several stages, with replacement or with
#' unequal probabilities, and components whose weights were shared from
#' another population. With `type = "auto"`, a replicate method is chosen for
#' the design of each frame. A two-phase component is not exported.
#'
#' A component finalized from a reserve ([reserve_lists]) is exported with
#' added rows for the ineligible units and nonrespondents removed at
#' finalization. Each added row has the key and membership of the unit it
#' represents and the compositing factor of that unit. These values are
#' recorded when the reserve is finalized, so the membership columns must be
#' in the sample at that time.
#'
#' @details
#' # The compositing factor
#'
#' `theta = NULL` gives the multiplicity estimator (Mecatti 2007). A unit in
#' `m` frames contributes `1/m` of its weight through each of them. The
#' estimator is defined for any number of frames and requires no factor.
#'
#' An explicit `theta` is the constant factor of Hartley (1962) and applies to
#' two frames only, with `theta` of the weight of an overlapping unit through
#' the first frame of the stack. With more frames, the factors are defined per
#' domain, up to `2^K - 1` of them, each summing to one over the frames of its
#' domain. A single number does not define them, so `theta` must be `NULL` for
#' a stack of more than two frames.
#'
#' # Replicate methods by frame
#'
#' With `type = "auto"`, the method of each component is `"JKn"` for a
#' stratified or PPS first stage and `"JK1"` otherwise, so the frames can have
#' different jackknives. Each block keeps the `scale` and `rscales` of its
#' component, combined so that the design has `scale = 1`. The contribution of
#' a block depends only on its own columns, so the frames can use different
#' methods.
#'
#' # Centering
#'
#' The export fixes `mse = TRUE` to center each block at the combined
#' estimate, so the contributions of the blocks add up. `mse` is therefore
#' not accepted as an argument. Centering at the mean would center at the
#' mean over all columns and mix the blocks.
#'
#' # Pseudo-maximum likelihood
#'
#' `estimator = "pml"` is the estimator of Skinner and Rao (1996) for two
#' frames of known sizes \eqn{N_A}{N_A} and \eqn{N_B}{N_B}. The weights of each
#' frame are first scaled to sum to its size, the ratio weights
#' \eqn{w_i' = N_A w_i / \sum_{s_A} w_j}{w'_i = N_A w_i / sum(w_j over s_A)}
#' of Skinner and Rao (1996, sec. 3). Weights that already sum to the frame
#' size are unchanged. Let \eqn{\hat N_a}{N_a} and \eqn{\hat N_{ab}^A}{N_ab^A}
#' be the counts these weights give for the sample of the first frame outside
#' and inside the overlap, and \eqn{\hat N_b}{N_b} and
#' \eqn{\hat N_{ab}^B}{N_ab^B} those of the second. The estimated size of the
#' overlap is the smaller root \eqn{\hat N_{ab}}{N_ab} of
#' \eqn{a x^2 - b x + c = 0}{a x^2 - b x + c = 0}, with
#' \deqn{a = \frac{\theta}{N_B} + \frac{1 - \theta}{N_A},}{a = theta / N_B + (1 - theta) / N_A,}
#' \deqn{b = 1 + \frac{\theta \hat N_{ab}^A}{N_B} + \frac{(1 - \theta) \hat N_{ab}^B}{N_A},}{b = 1 + theta N_ab^A / N_B + (1 - theta) N_ab^B / N_A,}
#' \deqn{c = \theta \hat N_{ab}^A + (1 - \theta) \hat N_{ab}^B.}{c = theta N_ab^A + (1 - theta) N_ab^B.}
#' The ratio weights of the first frame are multiplied by
#' \eqn{(N_A - \hat N_{ab}) / \hat N_a}{(N_A - N_ab) / N_a} outside the
#' overlap and by \eqn{\theta \hat N_{ab} / (\theta \hat N_{ab}^A +
#' (1 - \theta) \hat N_{ab}^B)}{theta N_ab / (theta N_ab^A + (1 - theta)
#' N_ab^B)} inside it, with \eqn{N_B}{N_B}, \eqn{\hat N_b}{N_b} and
#' \eqn{1 - \theta}{1 - theta} for the second frame (Lohr 2009, eq. 6).
#'
#' For \eqn{\theta}{theta} strictly between 0 and 1, the root lies strictly
#' between zero and the smaller frame size, so every weight outside the
#' overlap is positive. At \eqn{\theta = 0}{theta = 0}, the root is the smaller
#' of \eqn{N_A}{N_A} and \eqn{\hat N_{ab}^B}{N_ab^B}, which gives a weight of
#' zero to the units of the first frame outside the overlap when the estimate
#' of the second frame reaches \eqn{N_A}{N_A}, and likewise at
#' \eqn{\theta = 1}{theta = 1}. The export stops with an error on such a
#' sample, in the full sample or in a replicate. One set of weights serves
#' every variable, and the weights of the units of each frame sum to the size
#' of that frame.
#'
#' Each replicate recomputes the ratio weights, the counts, the root and the
#' weights from its own weights, so the variance includes the estimation of
#' the overlap size. With `theta = NULL`, the factor is the one that minimizes
#' the variance of the estimated overlap size,
#' \eqn{\hat N_a N_B v_B / (\hat N_a N_B v_B + \hat N_b N_A v_A)}{N_a N_B v_B /
#' (N_a N_B v_B + N_b N_A v_A)}, where \eqn{v_A}{v_A} and \eqn{v_B}{v_B} are
#' the replicate variances of \eqn{\hat N_{ab}^A}{N_ab^A} and
#' \eqn{\hat N_{ab}^B}{N_ab^B} (Lohr 2009, eq. 7). The factor is estimated
#' once and held fixed across the replicates, and it is recorded with the
#' frame sizes in the `"samplyr_frame_stack"` attribute of the design.
#'
#' The estimator is design-consistent and not unbiased (Skinner and Rao
#' 1996). Its bias decreases as the samples grow, and it can be large in small
#' samples drawn with unequal probabilities, with or without replacement.
#' Because one set of weights serves every variable, a variable nearly
#' proportional to the size measure of a frame drawn with unequal
#' probabilities can be estimated more precisely with
#' `estimator = "constant"`, which keeps the inverse-probability weights of
#' that frame within each domain.
#'
#' The frame sizes are the unit counts recorded in the frame digest of each
#' component, so every component must be drawn in one stage of elements and
#' have a frame digest. Each sample must have units inside and outside the
#' overlap, and the weights of a component must not be shared or adjusted at
#' the finalization of a reserve.
#'
#' # The returned data
#'
#' The rows are the rows of the components in stack order, with `.frame` and
#' `.domain` from [as.data.frame.frame_stack()] in front. `.weight` contains
#' the composited weight, equal to the weight of the design. Every other
#' generated column comes from the component and describes its selection only.
#'
#' @param x A `frame_stack` from [stack_frames()].
#' @param ... Passed to [as_svrepdesign()] for every component and to the
#'   replicate-weight generator, such as `replicates` or `fay.rho`. `mse` is
#'   not accepted.
#' @param estimator `"constant"`, the default, or `"expected"`, which requires
#'   the `overlaps` declared on the stack. [as_svydesign.frame_stack()]
#'   describes both. In this export, the expected estimator accepts any number
#'   of frames, and frames drawn with replacement or minimum replacement, whose
#'   overlaps are expected hits. Each selected row of a unit then has a weight
#'   of one over the sum of the values of the unit across the frames, which is
#'   the expected number of rows of the unit in the stack. This is the
#'   estimator of Singh and Mecatti (2011, eq. 2) with the number of hits as
#'   the variable observed in each frame. It is unbiased for a total when the
#'   values are exact and their sum is positive for every unit of the
#'   population. `"pml"` is the pseudo-maximum-likelihood estimator for two
#'   frames of known sizes, described below, and is available in this export
#'   only.
#' @param theta The compositing factor of the overlapping units of the first
#'   frame, a single number in `[0, 1]`, for two frames only. `NULL`, the
#'   default, gives the multiplicity estimator for any number of frames. With
#'   `estimator = "pml"`, `theta` is the factor of that estimator, and `NULL`
#'   estimates it.
#' @param type,systematic_variance Passed to [as_svrepdesign()] for every
#'   component.
#'
#' @return A `svyrep.design` object from the survey package.
#'
#' @references
#' Hartley, H. O. (1962). Multiple frame surveys. *Proceedings of the Social
#' Statistics Section, American Statistical Association*, 203-206.
#'
#' Kalton, G. and Anderson, D. W. (1986). Sampling rare populations.
#' *Journal of the Royal Statistical Society, Series A*, 149(1), 65-82.
#'
#' Lohr, S. L. (2009). Multiple-frame surveys. In D. Pfeffermann and C. R.
#' Rao (eds.), *Handbook of Statistics 29A. Sample Surveys: Design, Methods
#' and Applications*, 71-88. Elsevier.
#'
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' Mecatti, F. (2007). A single frame multiplicity estimator for multiple
#' frame surveys. *Survey Methodology*, 33(2), 151-157.
#'
#' Singh, A. C. and Mecatti, F. (2011). Generalized multiplicity-adjusted
#' Horvitz-Thompson estimation as a unified approach to multiple frame
#' surveys. *Journal of Official Statistics*, 27(4), 633-650.
#'
#' Skinner, C. J. and Rao, J. N. K. (1996). Estimation in dual frame
#' surveys with complex designs. *Journal of the American Statistical
#' Association*, 91(433), 349-356.
#'
#' @examplesIf requireNamespace("survey", quietly = TRUE)
#' set.seed(1)
#' population <- data.frame(
#'   person_id = 1:200,
#'   spend = stats::rnorm(200, 100, 10),
#'   in_landline = rep(c(TRUE, FALSE), times = c(140, 60)),
#'   in_cell = rep(c(FALSE, TRUE), times = c(60, 140))
#' )
#'
#' frames <- stack_frames(
#'   landline = sampling_design() |>
#'     draw(n = 40) |>
#'     execute(population[population$in_landline, ], seed = 1),
#'   cell = sampling_design() |>
#'     draw(n = 50) |>
#'     execute(population[population$in_cell, ], seed = 2),
#'   membership = c(landline = "in_landline", cell = "in_cell"),
#'   key = person_id
#' )
#'
#' rep_svy <- as_svrepdesign(frames, type = "bootstrap", replicates = 50)
#' survey::svytotal(~spend, rep_svy)
#'
#' ## Pseudo-maximum-likelihood estimate
#' set.seed(3)
#' pml <- as_svrepdesign(
#'   frames,
#'   estimator = "pml",
#'   type = "bootstrap",
#'   replicates = 50
#' )
#' survey::svytotal(~spend, pml)
#'
#' @seealso [as_svydesign.frame_stack()] for the linearized route,
#'   [stack_frames()] for building the collection
#'
#' @family multiple frames
#' @export
as_svrepdesign.frame_stack <- function(
  x,
  ...,
  estimator = c("constant", "expected", "pml"),
  theta = NULL,
  type = c(
    "auto",
    "JK1",
    "JKn",
    "BRR",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "Fay"
  ),
  systematic_variance = c("warn", "approximate", "error")
) {
  estimator <- with_error_class(
    rlang::arg_match(estimator),
    "samplyr_error_survey_argument"
  )
  systematic_variance <- with_error_class(
    rlang::arg_match(systematic_variance),
    "samplyr_error_survey_argument"
  )
  type <- with_error_class(
    rlang::arg_match(type),
    "samplyr_error_survey_argument"
  )
  rlang::check_installed(
    "survey",
    version = "4.5",
    reason = "to convert a frame stack to a replicate-weight survey design."
  )
  check_multiframe_rep_dots(enquos(...))
  warn_replicate_argument_ignored(type, list(...))
  check_multiframe_rep_support(x, "as_svrepdesign")
  check_stack_prn_coupling(x, "as_svrepdesign")
  check_stack_variance_strata(x, "as_svrepdesign")
  check_multiframe_estimator(x, estimator, theta, "as_svrepdesign")
  # Pseudo-maximum-likelihood weights are recomputed in every replicate,
  # so the blocks are combined uncomposited first.
  pml <- if (identical(estimator, "pml")) {
    c(multiframe_pml_spec(x, theta), list(type = type))
  }
  factors <- if (is_null(pml)) {
    multiframe_compositing_factors(x, theta, estimator)
  } else {
    lapply(x, function(component) rep(1, nrow(component)))
  }

  components <- lapply(names(x), function(nm) {
    # Report coverage and ignored arguments once over the frame union.
    withCallingHandlers(
      do.call(
        as_svrepdesign,
        c(
          list(x[[nm]]),
          list(...),
          list(
            type = type,
            systematic_variance = systematic_variance,
            mse = TRUE
          )
        )
      ),
      samplyr_warning_unlinked_cluster = function(w) {
        rlang::cnd_muffle(w)
      },
      samplyr_warning_replicate_argument_ignored = function(w) {
        rlang::cnd_muffle(w)
      }
    )
  })
  names(components) <- names(x)
  # The rows added by a finalized reserve use the membership of their units.
  call <- current_env()
  added <- if (is_null(pml)) {
    lapply(stats::setNames(seq_along(x), names(x)), function(q) {
      m <- reserve_added_membership(
        x,
        names(x)[[q]],
        components[[q]],
        call = call
      )
      if (!is_null(m)) compositing_factors_of(m, q, theta)
    })
  }

  report_share_coverage(
    combine_frame_replicates(
      x,
      components,
      factors,
      added,
      pml = pml,
      compress = list(...)[["compress"]]
    ),
    stack_share_coverage(x),
    where = " from any frame of this stack"
  )
}
