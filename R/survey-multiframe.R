#' Refuse a component exported as drawn with replacement
#'
#' survey's dual-frame variance builds each component's pairwise terms from
#' its units' selection probabilities, as for a draw without replacement,
#' whatever correction the component carries. A component exported with no
#' finite correction, such as a draw by `srswr`, a PPS draw with replacement
#' or minimum replacement, or a settled reserve read by ultimate clusters,
#' then has its variance understated, by about 7% for eight draws of thirty.
#' The replicate export keeps each frame's own variance.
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
      "i" = "{.fn survey::multiframe} computes each frame's variance from its
             units' selection probabilities as for a draw without
             replacement, which understates the variance of a draw with
             replacement.",
      "i" = "Use {.fn as_svrepdesign} on the stack, whose replicates keep each
             frame's own variance."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Refuse a component drawn with unequal probabilities without replacement
#'
#' survey exports such a frame with Brewer's approximation, which
#' `survey::multiframe()` does not carry: it builds the frame's pairwise
#' terms as for equal-probability sampling without replacement, which gave
#' a negative variance for a Brewer frame composited with `theta = 1`. A
#' frame given a `pps` object of its own, such as Poisson sampling, keeps
#' its terms, and a frame taken whole has none to misread.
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
      "x" = "{cli::qty(length(unequal))}Frame{?s} {.val {unequal}}
             {?is/are} exported with Brewer's approximation, which
             {.fn survey::multiframe} does not carry: it reads the frame as
             drawn with equal probabilities, and its variance can be
             negative.",
      "i" = "Use {.fn as_svrepdesign} on the stack, whose replicates keep each
             frame's own variance."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Refuse a component whose stages survey's dual-frame estimator cannot read
#'
#' `survey::multiframe()` checks each component with one selection
#' probability per stage, and a multi-stage export carries one for the whole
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
        "x" = "{.fn survey::multiframe} reads one selection probability per
               stage, and the export of a multi-stage sample carries one for
               the whole design.",
        "i" = "{.fn as_svrepdesign} replicates each frame's stages and
               composites the replicate weights."
      ),
      class = "samplyr_error_survey_multiframe_stages",
      call = call
    )
  }
  invisible(NULL)
}

#' Two arguments of the per-component export that a stack cannot carry
#'
#' Both would otherwise be forwarded to every component. `pps` describes one
#' design's joint probabilities, so sending it to both is a wrong variance
#' rather than an error survey would catch, and `method` belongs to the
#' two-phase path a component may not take at all.
#' @noRd
check_multiframe_dots <- function(dots, call = caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  if ("pps" %in% nms) {
    abort_samplyr(
      c(
        "{.arg pps} describes one component, not a stack.",
        "i" = "A joint-probability matrix belongs to the design that
               produced it, and forwarding one to every component would
               compute a variance from the wrong probabilities.",
        "i" = "Export the component on its own with
               {.code as_svydesign(frames[[\"<frame name>\"]], pps = ...)} to
               inspect it."
      ),
      class = "samplyr_error_survey_multiframe_argument",
      call = call
    )
  }
  if ("method" %in% nms) {
    abort_samplyr(
      c(
        "{.arg method} is an argument of the two-phase export.",
        "i" = "A component of a stack is exported with
               {.fn survey::svydesign}, and a two-phase component is refused
               outright."
      ),
      class = "samplyr_error_survey_multiframe_argument",
      call = call
    )
  }

  check_forwarded_args(
    dots,
    owned = c("estimator", "theta", "nest", "systematic_variance"),
    # `nest` is consumed here and `pps` was refused above.
    accepted = setdiff(svydesign_accepted_args, "pps"),
    derived = svydesign_derived_args,
    forwarded_to = "survey::svydesign",
    call = call
  )
}

#' What survey's dual-frame estimator will take
#'
#' Mirrors `survey_validate_phase_support()`: the ceiling belongs to the
#' export, not to the design layer, so `stack_frames()` stays K-general and
#' the refusal is stated here.
#' @noRd
survey_validate_multiframe_support <- function(
  x,
  fn_name,
  call = caller_env()
) {
  if (length(x) != 2L) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} only supports stacks of two frames.",
        "i" = "This stack has {length(x)}.",
        "i" = "{.fn survey::multiframe} composites two frames. The
               multiplicity estimator is defined for any number, and
               {.fn stack_frames} records any number."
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
        "{.fn {fn_name}} does not composite a shared estimation weight.",
        "x" = "{cli::qty(length(shared))}Frame{?s} {.val {shared}}
               carr{?ies/y} weights shared from another population.",
        "i" = "A shared weight linearizes as its source-target contributions,
               and {.fn survey::multiframe} reads one selection probability
               per row, which a contribution is not.",
        "i" = "Export that component on its own with
               {.code as_svydesign(frames[[\"<frame name>\"]])}, which does
               take the contributions, or the whole stack with
               {.fn as_svrepdesign}."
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
        "{.fn {fn_name}} cannot take a two-phase component.",
        "x" = "{cli::qty(length(twophase))}Frame{?s} {.val {twophase}}
               {?is/are} two-phase.",
        "i" = "A two-phase sample is exported with {.fn survey::twophase},
               and {.fn survey::multiframe} accepts only the designs
               {.fn survey::svydesign} builds."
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
        "i" = "It is the share of an overlapping unit's weight carried by the
               first frame, and the second carries {.code 1 - theta}.",
        "i" = "Use {.code theta = NULL} for the multiplicity estimator."
      ),
      class = "samplyr_error_survey_multiframe_theta",
      call = call
    )
  }
  theta
}

#' What the expected estimator needs, and what it cannot be given
#'
#' Every refusal here prevents a number rather than standing in for something
#' unbuilt: the estimator has no meaning without overlaps, `theta` is silently
#' discarded by survey under it, and neither a realized weight-share weight
#' nor a weight adjusted at a reserve settlement is an inclusion probability.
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
        "{.code estimator = \"expected\"} cannot take a component whose
         weights were shared from another population.",
        "x" = "{cli::qty(length(shared))}Frame{?s} {.val {shared}}
               carr{?ies/y} shared weights.",
        "i" = "The estimator combines inverse inclusion probabilities
               harmonically. A shared weight is a realized random quantity
               whose expectation carries the unbiasedness of a total, and
               putting realized values through that combination has no
               unbiasedness result behind it.",
        "i" = "Use {.code estimator = \"constant\"}, whose factors apply to
               components that are each unbiased for their own domain."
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
        "{.code estimator = \"expected\"} cannot take a component settled from
         a reserve list.",
        "x" = "{cli::qty(length(settled))}Frame{?s} {.val {settled}}
               carr{?ies/y} weights adjusted at settlement.",
        "i" = "The estimator combines inverse inclusion probabilities
               harmonically, and a settled weight is a realized random
               quantity: in a two-frame simulation the estimate of the
               overlap was biased even with each unit's true chance of
               responding in the settled frame.",
        "i" = "Use {.code estimator = \"constant\"}, whose factors apply to
               components that are each unbiased for their own domain."
      ),
      class = "samplyr_error_survey_weight_contract",
      call = call
    )
  }

  if (is_null(attr(x, "overlaps"))) {
    abort_samplyr(
      c(
        "{.code estimator = \"expected\"} needs the chance each unit had in
         every frame.",
        "i" = "It weights a unit by {.code 1 / sum(pi)} over the frames
               reaching it, which membership alone does not give.",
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
        "i" = "That estimator takes a unit's whole weight from its chances in
               the frames reaching it, so there is no share left to split.",
        "i" = "{.arg theta} belongs to {.code estimator = \"constant\"}.
               survey would discard it here without saying so."
      ),
      class = "samplyr_error_survey_multiframe_theta",
      call = call
    )
  }
  invisible(NULL)
}

#' Refuse expected weights read from a register not checked unit by unit
#'
#' The status of each frame is the result of `check_register_record()`,
#' kept by `exante_overlaps()`. Only an exact register ties every key to its
#' chance, and a register whose chances read no column has nothing to tie.
#' Resolved overlaps without a status for a frame, as a stack built before
#' it was kept, are refused too.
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
      "{.code estimator = \"expected\"} needs registers checked unit by unit
       against the frames the samples were drawn from.",
      if (length(unverified) > 0L) {
        c(
          "x" = "The register{?s} of {.val {unverified}} {?is/are} not the frame
                 {.fn execute} used, row for row and column for column."
        )
      },
      if (length(unchecked) > 0L) {
        c(
          "x" = "{.val {unchecked}} record{?s/} no usable frame digest to check
                 {cli::qty(length(unchecked))}{?its/their} register against."
        )
      },
      if (length(unrecorded) > 0L) {
        c(
          "x" = "The stack holds no record of the register check for
                 {.val {unrecorded}}."
        )
      },
      "i" = "The estimator reads the chance of every unit, selected or not.
             Weights and chances that match as sets cannot show that two
             unselected units did not trade chances, which changes the
             estimate.",
      if (length(unverified) > 0L) {
        c(
          "i" = "Pass the frame {.fn execute} used for {.val {unverified}} to
                 {.fn exante_overlaps}, unchanged, and stack the components
                 again."
        )
      },
      if (length(unchecked) > 0L) {
        c(
          "i" = "For {.val {unchecked}}, declare the chances with
                 {.fn declared_overlaps}."
        )
      },
      if (length(unrecorded) > 0L) {
        c(
          "i" = "Stack the components again with {.fn exante_overlaps}, which
                 records it."
        )
      }
    ),
    class = "samplyr_error_register_unverified",
    call = call
  )
}

#' The row of its stack component behind each row a component exports
#'
#' A component's export can add rows, such as the ineligible units of a
#' settled reserve, which have no `.sample_id` and map to `NA`. A shared
#' component exports its target rows, one for each, without it.
#' @param designs The exported components, named by frame, or `NULL` for
#'   the components' own rows.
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
#' Zero still marks a frame the unit does not belong to, which is the absence
#' survey's own formula reads and removes. A member with no chance in a frame is
#' zero too, and adds nothing to the unit's sum either way. No exported row is
#' added here: the only components that add rows, settled reserves, are refused
#' under this estimator.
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
#' survey reads the column belonging to the *other* frame by position in the
#' designs list, so these columns follow the stack's order and not the order
#' the membership mapping happened to be written in. Getting that wrong
#' produces a number rather than an error. A row the export added stands in
#' its own frame alone, unless it stands for a unit a settled reserve
#' dropped, which keeps that unit's membership.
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

#' Coverage over the union of the components that can speak about it
#'
#' A stack with no shared component has no link structure and so nothing to
#' report. Where every component is one, the union is the clusters all of them
#' name, and the digest decides whether their silences are comparable.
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

#' The one argument of the per-component export a stack cannot carry
#' @noRd
check_multiframe_rep_dots <- function(dots, call = caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  if ("mse" %in% nms) {
    abort_samplyr(
      c(
        "{.arg mse} is not accepted for a stack of frames.",
        "i" = "Each block of replicate columns is centered at the full
               combined estimate, which is what makes the frames'
               contributions add up.",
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
  # Identify a two-phase component before its own export refuses it.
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
        "{.fn {fn_name}} does not support two-phase samples.",
        "x" = "{cli::qty(length(twophase))}Frame{?s} {.val {twophase}}
               {?is/are} two-phase.",
        "i" = "Use {.fn as_svydesign} for two-phase linearization export."
      ),
      class = "samplyr_error_svrep_twophase_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' The share of each unit's weight its own frame carries
#'
#' One vector per component, in stack order. The multiplicity form reads the
#' number of frames reaching a unit straight off the membership matrix, so it
#' needs no argument and is defined whatever the number of frames is.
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
        "A single {.arg theta} composites two frames.",
        "x" = "This stack has {length(x)}.",
        "i" = "Above two frames the factors are per domain rather than per
               frame, up to {.code 2^K - 1} of them, each summing to one over
               the frames in that domain. One number is not a partial
               statement of that.",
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

#' The membership of the units a settled component's added rows stand for
#'
#' A settled reserve's export adds rows for the attempted units the sample
#' drops, and its settlement records those units with their columns. `NULL`
#' for a component whose export added no such row. Otherwise a logical
#' matrix with one row per exported row, `NA` on the sample's rows. A
#' recorded unit without a membership column, which was joined to the
#' sample after it was settled, is refused: its compositing factor would
#' be a guess.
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
        "Frame {.val {nm}}'s settled reserve estimates ineligible units no
         field record names.",
        "x" = "A pool whose attempted units were all of unknown eligibility
               carries its estimated ineligible units in a row of their own,
               and their membership in the other frames is unknown, so their
               compositing factor would be a guess.",
        "i" = "Export the component on its own, or settle the pool with the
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
        "Frame {.val {nm}}'s settled reserve drops units whose membership is
         not recorded.",
        "x" = "Its settlement kept no value of {.val {missing}} for the
               ineligible units and nonrespondents it drops.",
        "i" = "The export composites the row standing for each such unit
               with that unit's membership. Add the membership columns to
               the list before settling it."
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

#' What the pseudo-maximum-likelihood estimator needs of a stack
#'
#' Two frames whose sizes are known, here the count of the frame's units
#' each component's digest records, and the three domains observed: units
#' of each frame alone and units of both, in both samples.
#' @noRd
check_multiframe_pml <- function(x, theta, call = caller_env()) {
  refuse <- function(
    why,
    class = "samplyr_error_survey_multiframe_unsupported"
  ) {
    abort_samplyr(
      c("{.code estimator = \"pml\"} cannot take this stack.", "x" = why),
      class = class,
      call = call
    )
  }
  if (length(x) != 2L) {
    refuse("It has {length(x)} frames, and the estimator is built for two.")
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
          nm,
          " carries shared or settled weights, which
        are not the inverse chances the estimator adjusts."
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
        "Frame ",
        names(x)[[q]],
        "'s sample holds ",
        if (any(overlap)) {
          "no unit outside the other frame"
        } else {
          "no unit of the other frame"
        },
        ", and the estimator needs both kinds in each sample."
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
  digest <- get_frame_digest(component)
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
        "{.code estimator = \"pml\"} needs the size of frame {.val {nm}}.",
        "x" = "It is read from the frame digest of a sample drawn in one
               stage of elements, which this component does not have.",
        "i" = "Use {.code estimator = \"constant\"}, which needs no frame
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
#' `scale` holds, for each frame, the factor of each column that brings the
#' frame's weights to its size. A column whose frame weights total zero
#' keeps zero sizes, which the domain check refuses.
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
#' The factors apply to the weights as given, so each carries its frame's
#' scale to the ratio weights.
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

#' Refuse a sample whose pseudo-ML weights are not all positive
#'
#' On ratio weights the root stays below both frame sizes for theta inside
#' (0, 1). At theta = 0 it can equal N_A, which leaves the units of frame A
#' alone with no weight, and at theta = 1 likewise for frame B.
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
             which a {.arg theta} of 0 or 1 allows.",
      "i" = "{.code estimator = \"constant\"} composites the weights without
             estimating the overlap size."
    ),
    class = "samplyr_error_survey_multiframe_unsupported",
    call = call
  )
}

#' Refuse replicates that leave a domain of the pseudo-ML estimator empty
#'
#' The estimator divides each domain's weights by the domain's estimated
#' total, recomputed in every replicate, so a replicate column in which
#' either frame alone or the overlap totals zero has no weight to give.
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
      "{.code estimator = \"pml\"} cannot take these {.val {type}}
       replicates.",
      "x" = "{n_cols} replicate{?s} hold{?s/} no {domain}, and the estimator
             divides by that domain's total in every replicate.",
      "i" = "More sampled units in each domain, or samples stratified by
             the domain, keep it in every replicate."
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
#' In a column belonging to frame `q` only frame `q` varies, and every other
#' frame sits at its full-sample composited weight. So the squared deviation a
#' column contributes is frame `q`'s alone, and the combined variance is the
#' sum over frames of what each would have computed by itself. That is the
#' variance independent selection from each frame gives.
#'
#' Each component's `scale` is folded into its `rscales` and the combined
#' design carries `scale = 1`. Both have to travel: a jackknife leaves `scale`
#' at one and puts its factors in `rscales`, while a bootstrap does the
#' opposite, so keeping only one of them is undetectable under one method and
#' wrong under the other.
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
      # A row for a settled reserve's dropped unit takes that unit's factor,
      # and any other added row its own frame's.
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

#' The stack's rows in the order its components exported them
#'
#' A zero row a component added belongs to its own frame alone, and keeps
#' the columns its export gave it. A row standing for a unit a settled
#' reserve dropped takes that unit's key, membership and declared overlaps
#' instead.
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
    # A row for a settled reserve's dropped unit carries that unit's key,
    # membership and declared overlaps, and no other column of it.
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
#' Exports a [stack_frames()] collection to `survey::multiframe()`, which
#' composites the frames into one estimator. Every component is exported on
#' its own with [as_svydesign()], so each keeps its own strata, clusters and
#' variance treatment, and the compositing is applied on top of them.
#'
#' @details
#' # The compositing factor
#'
#' `theta` is Hartley's constant factor: a unit belonging to both frames
#' contributes `theta` of its weight through the first frame and `1 - theta`
#' through the second, so the two contributions sum to one whichever frame
#' selected it. A unit belonging to one frame alone keeps its full weight.
#'
#' `theta` belongs to the first frame of the stack. Reversing the
#' components and asking for the same estimator means asking for
#' `1 - theta`. Only `theta = 0.5` is invariant to the order they were
#' stacked in.
#'
#' `theta = NULL` is the multiplicity estimator, which gives every frame
#' reaching a unit an equal share and is `theta = 0.5` for two frames.
#' samplyr resolves it and passes the value on. It never forwards `NULL`,
#' which survey reads as the ratio of the frames' mean sampling weights: a
#' data-dependent heuristic standing in for frame size over sample size,
#' rather than a neutral default.
#'
#' # What is not exported this way
#'
#' `survey::multiframe()` takes two frames. A stack of more is refused here
#' rather than at the design layer, the same split [as_svydesign()] already
#' runs for phases, which chain without a bound while the export stops at
#' two.
#'
#' A two-phase component is refused as well: `as_svydesign()` exports one with
#' `survey::twophase()`, and `multiframe()` accepts only the objects
#' `survey::svydesign()` builds. So is a component drawn in several stages,
#' since `multiframe()` reads one selection probability per stage and the export
#' carries one for the whole design. [as_svrepdesign()] replicates such a stack.
#'
#' So is a frame exported as drawn with replacement, such as a draw by
#' `srswr`, a PPS draw with replacement or minimum replacement, or a settled
#' reserve list.
#' `multiframe()` computes each frame's variance as for a draw without
#' replacement, which understates it there. A frame drawn with unequal
#' probabilities without replacement, such as `pps_brewer` or
#' `pps_systematic`, is refused with the same class, since `multiframe()`
#' reads it as drawn with equal probabilities, and its variance can then be
#' negative. Poisson sampling keeps its own variance. [as_svrepdesign()]
#' keeps each frame's own variance.
#'
#' # The expected estimator
#'
#' `estimator = "expected"` needs the chance a unit had in every frame,
#' including the frames it was not selected from, which is what
#' [stack_frames()]'s `overlaps` argument declares. The composited weight is
#' then one over the sum of those chances, and it owes nothing to the design
#' weight, which cancels. A frame drawn with replacement, whose chances are
#' expected hits, is refused by this export as said above, and
#' [as_svrepdesign()] takes it.
#' With chances resolved by [exante_overlaps()], both exports refuse it
#' when a register could not be checked unit by unit against the frame its
#' component was drawn from (`samplyr_error_register_unverified`).
#'
#' The estimator of Bankier (1986), often named with this one, is another.
#' It keeps each unit once and weights it by one over its probability of
#' selection in at least one frame.
#'
#' samplyr hands survey the **weight** form of those chances, never the
#' probabilities, whichever way they were declared. `survey::multiframe()`
#' infers the scale from the values, reading a matrix as weights when no
#' non-zero entry in some frame falls below one, and that is reachable
#' whenever a frame is a census or its overlapping units are certainties.
#' Values at or above one are unambiguous under the same rule, so there is
#' nothing left to infer.
#'
#' It is refused for a component whose weights were shared from another
#' population, or adjusted when a reserve list was settled: the combination
#' is harmonic, and such a realized weight is a random variable rather than
#' an inverse inclusion probability.
#'
#' # Means of a variable with missing values
#'
#' In survey 4.5, `svymean(..., na.rm = TRUE)` on the returned design keeps
#' the rows whose value is missing in its denominator, so the mean is wrong.
#' `svytotal(..., na.rm = TRUE)` is not affected, nor is the design
#' [as_svrepdesign()] returns.
#'
#' @param x A `frame_stack` from [stack_frames()].
#' @param ... Forwarded to `survey::svydesign()` for every component. `pps`
#'   is refused, because a joint-probability matrix describes one component
#'   and there is no way to say which.
#' @param estimator `"constant"`, the default, is Hartley's: a fixed share of
#'   an overlapping unit's weight through each frame. `"expected"` is the
#'   single-frame estimator of Kalton and Anderson (1986), which keeps a
#'   unit once for each selection and weights it by one over the sum of its
#'   chances across the frames reaching it, and so needs the `overlaps`
#'   declared on the stack.
#' @param theta The compositing factor applied to the first frame's
#'   overlapping units, a single number in `[0, 1]`. `NULL`, the default, is
#'   the multiplicity estimator. It belongs to `estimator = "constant"` and is
#'   refused for the other, which would otherwise discard it.
#' @param nest,systematic_variance Passed to [as_svydesign()] for every
#'   component.
#'
#' @return A `dualframe` object from the survey package, which
#'   `survey::svytotal()`, `svymean()`, `svyglm()` and their relatives accept.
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
#' @examplesIf requireNamespace("survey", quietly = TRUE)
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
#' # The multiplicity estimator: an overlap unit counts half in each frame.
#' svy <- as_svydesign(frames)
#' survey::svytotal(~spend, svy)
#'
#' # Hartley's estimator with a stated factor on the landline frame.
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
      do.call(
        as_svydesign,
        c(
          list(x[[nm]]),
          list(...),
          list(nest = nest, systematic_variance = systematic_variance)
        )
      )
    }),
    names(x)
  )

  check_multiframe_component_stages(designs, names(x))
  check_multiframe_component_replacement(designs, names(x))
  check_multiframe_component_unequal(x, designs, names(x))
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
#' Exports a [stack_frames()] collection to one `svyrep.design` whose
#' replicate columns are grouped in blocks, one block per frame. In a column
#' belonging to frame `q` only frame `q` varies and every other frame stays at
#' its full-sample weight, so the combined variance is the sum of the frames'
#' own contributions, which is what independent selection from each frame
#' gives.
#'
#' Unlike the linearized route this takes any number of frames, exports a
#' component whose weights were shared from another population, and lets each
#' frame use the replicate method that suits its own design.
#'
#' It also exports a component settled from a reserve list, whose export adds
#' rows for the ineligible units and nonrespondents the settlement dropped
#' ([reserve_lists]). Each such row carries the key and membership of the
#' unit it stands for and composites with that unit's factor. Those values
#' are recorded when the list is settled, so the membership columns must be
#' on the list by then.
#'
#' @details
#' # The compositing factor
#'
#' `theta = NULL` is the multiplicity estimator: a unit reached by `m` frames
#' contributes `1/m` of its weight through each of them. It is defined for any
#' number of frames and needs nothing stated.
#'
#' An explicit `theta` is Hartley's constant factor and applies to **two**
#' frames only, the first frame of the stack carrying `theta` of an
#' overlapping unit's weight. Above two frames the factors are per domain
#' rather than per frame, up to `2^K - 1` of them each summing to one over the
#' frames in that domain, so a single number is not a partial answer but a
#' wrong one. It is refused rather than recycled.
#'
#' # Replicate methods may differ between frames
#'
#' `type = "auto"` picks a method per component, `"JKn"` for a stratified or
#' PPS first stage and `"JK1"` otherwise, so the frames can take different
#' jackknives. Each block keeps
#' its own component's `scale` and `rscales`, folded together so the combined
#' design carries `scale = 1`, and mixing methods costs nothing: the blocks do
#' not interact.
#'
#' # Centering
#'
#' Every block is centered at the full combined estimate, which is what makes
#' the block contributions add up. `mse` is therefore not accepted: with
#' mean-centering survey would center at the mean over *all* columns and mix
#' the blocks together.
#'
#' # Pseudo-maximum likelihood
#'
#' `estimator = "pml"` is the estimator of Skinner and Rao (1996) for two
#' frames of known sizes \eqn{N_A}{N_A} and \eqn{N_B}{N_B}. Each frame's
#' weights are first scaled to sum to its size, the ratio weights
#' \eqn{w_i' = N_A w_i / \sum_{s_A} w_j}{w'_i = N_A w_i / sum(w_j over s_A)}
#' of Skinner and Rao (1996, sec. 3), which leave weights that already sum
#' to the frame's size unchanged. With \eqn{\hat N_a}{N_a} and
#' \eqn{\hat N_{ab}^A}{N_ab^A} the counts these weights give for the first
#' frame's sample outside and inside the overlap, and \eqn{\hat N_b}{N_b}
#' and \eqn{\hat N_{ab}^B}{N_ab^B} those of the second, the size of the
#' overlap is estimated by the smaller root
#' \eqn{\hat N_{ab}}{N_ab} of
#' \deqn{\left(\frac{\theta}{N_B} + \frac{1 - \theta}{N_A}\right) x^2 - \left(1 + \frac{\theta \hat N_{ab}^A}{N_B} + \frac{(1 - \theta) \hat N_{ab}^B}{N_A}\right) x + \theta \hat N_{ab}^A + (1 - \theta) \hat N_{ab}^B = 0,}{(theta / N_B + (1 - theta) / N_A) x^2 - (1 + theta N_ab^A / N_B + (1 - theta) N_ab^B / N_A) x + theta N_ab^A + (1 - theta) N_ab^B = 0,}
#' and the ratio weights of the first frame are multiplied by \eqn{(N_A - \hat N_{ab})
#' / \hat N_a}{(N_A - N_ab) / N_a} outside the overlap and by \eqn{\theta \hat
#' N_{ab} / (\theta \hat N_{ab}^A + (1 - \theta) \hat N_{ab}^B)}{theta N_ab /
#' (theta N_ab^A + (1 - theta) N_ab^B)} inside it, with \eqn{N_B}{N_B},
#' \eqn{\hat N_b}{N_b} and \eqn{1 - \theta}{1 - theta} for the second (Lohr
#' 2009, eq. 6). For \eqn{\theta}{theta} strictly between 0 and 1 the root
#' lies strictly between zero and the smaller frame size, so every weight
#' outside the overlap is positive. At \eqn{\theta = 0}{theta = 0} the root
#' is the smaller of \eqn{N_A}{N_A} and \eqn{\hat N_{ab}^B}{N_ab^B}, which
#' gives the first frame's units outside the overlap a weight of zero when
#' the second frame's estimate reaches \eqn{N_A}{N_A}, and likewise at
#' \eqn{\theta = 1}{theta = 1}. A sample in that case, in full or in a
#' replicate, is refused. One set of weights serves every
#' variable, and the weights of each frame's units sum to that frame's size.
#'
#' Every replicate recomputes the ratio weights, the counts, the root and the
#' weights from its own weights, so the variance carries the estimation of the
#' overlap. With `theta =
#' NULL` the factor is the one that minimizes the variance of the estimated
#' overlap size, \eqn{\hat N_a N_B v_B / (\hat N_a N_B v_B + \hat N_b N_A
#' v_A)}{N_a N_B v_B / (N_a N_B v_B + N_b N_A v_A)} for \eqn{v_A}{v_A} and
#' \eqn{v_B}{v_B} the replicate variances of \eqn{\hat N_{ab}^A}{N_ab^A} and
#' \eqn{\hat N_{ab}^B}{N_ab^B} (Lohr 2009, eq. 7). It is estimated once and held
#' across the replicates, and the design records it with the frame sizes in its
#' `"samplyr_frame_stack"` attribute.
#'
#' The estimator is design-consistent and not unbiased (Skinner and Rao
#' 1996). Its bias falls as the samples grow, and it can be large in small
#' samples drawn with unequal probabilities, with or without replacement.
#' Because one set of weights serves every variable, a variable close to
#' proportional to the size measure of a frame drawn with unequal
#' probabilities can be estimated more precisely with `estimator =
#' "constant"`, which keeps that frame's inverse-probability weights within
#' each domain.
#'
#' The frame sizes are the unit counts each component's frame digest
#' records, so every component must be drawn in one stage of elements with
#' a digest. Each
#' sample must hold units inside and outside the overlap, and components
#' with shared or settled weights are refused.
#'
#' # The returned data
#'
#' The rows are the components' rows in stack order, with `.frame` and
#' `.domain` from [as.data.frame.frame_stack()] in front. `.weight` holds the
#' **composited** weight, so it agrees with the design's own. Every other
#' generated column is the component's and describes its selection alone.
#'
#' @param x A `frame_stack` from [stack_frames()].
#' @param ... Passed to [as_svrepdesign()] for every component and on to the
#'   replicate-weight generator, such as `replicates` or `fay.rho`. `mse` is
#'   refused.
#' @param estimator `"constant"`, the default, or `"expected"`, which needs
#'   the `overlaps` declared on the stack. See [as_svydesign.frame_stack()],
#'   which documents both. Here the expected estimator takes any number of
#'   frames, since nothing is delegated to `survey::multiframe()`. It also
#'   takes a frame drawn with replacement or with minimum replacement, whose
#'   overlaps are expected hits. Each selected row of a unit is then
#'   weighted by one over the sum of the unit's values across the frames,
#'   which is the expected number of rows the unit has in the stack. This
#'   is the estimator of Singh and Mecatti (2011, eq. 2) with the number of
#'   hits as the variable observed in each frame. It is unbiased for a
#'   total when the values are exact and their sum is positive for every
#'   unit of the population. `"pml"`
#'   is the pseudo-maximum-likelihood estimator for two frames of known
#'   sizes, described below, which only this export offers.
#' @param theta The compositing factor for the first frame's overlapping
#'   units, a single number in `[0, 1]`, for two frames only. `NULL`, the
#'   default, is the multiplicity estimator and works for any number. With
#'   `estimator = "pml"` it is the factor of that estimator, and `NULL`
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
    # Report coverage once over the frame union.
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
      }
    )
  })
  names(components) <- names(x)
  # The rows a settled reserve adds composite with their units' membership.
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
