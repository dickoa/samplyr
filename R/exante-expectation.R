## Selection probabilities and expected hits resolved from a design

# Resolve the values in other frames with the allocation code of execution.
# Frame digests are not used, because they can bin values under internal keys.

#' Inclusion probabilities or expected hits without sampling
#'
#' @description
#' `exante_expectation()` returns, for each unit of a register, the expected
#' number of times the design selects it. The value is computed from the
#' design, not observed in a sample, so no random numbers are drawn and no
#' execution is required.
#'
#' When no method of the design can select a unit more than once, the value
#' is the first-order inclusion probability of the unit. When a stage is
#' drawn with replacement or with minimum replacement, the value is the
#' expected number of hits of the unit, which can exceed one. The column
#' `expectation_kind` identifies which of the two the result contains.
#'
#' By default, `exante_expectation()` requires exact values. Set
#' `allow_approximate = TRUE` to use the targets of `pps_sps`, `pps_pareto`
#' or registered methods that declare approximate probabilities. The result
#' labels them.
#'
#' Use the values to check a design against its frame before fieldwork, to
#' see the weights of a future sample, and to compare two designs unit by unit
#' with [compare_designs()]. A survey of one population through several
#' registers also requires them: the expected multiple-frame estimator uses
#' the inclusion probability of a unit in the frames it was *not* selected
#' from (Lohr 2021), and [exante_overlaps()] computes these values for a whole
#' [stack_frames()] collection.
#'
#' @details
#' The value is the product of the values of the stages. For a two-stage
#' design, it is the probability that the cluster of the unit is selected
#' times the probability of the unit within the cluster. Expected hits
#' multiply in the same way, because each hit of a cluster has a separate
#' selection at the next stage. The value is therefore the expected number of
#' rows of the unit in a sample, and the values sum to the expected number of
#' rows. This sum is the sample size only when the number of rows is fixed by
#' the design. With one cluster drawn from a cluster of one unit and a
#' cluster of four, the values sum to 2.5, and a sample has one row or four.
#'
#' The values of each stage come from the same allocation and probability
#' computations as in [execute()]. For an unadjusted single-phase sample, the
#' weights reproduce them: each row of a unit has a `.weight` equal to one over
#' the value of the unit. Agreement with the weights shows that the same targets
#' were used. It does not show that approximate targets are the actual inclusion
#' probabilities of the method.
#'
#' A unit whose stage values are all positive, but whose product is too small
#' to be stored as a number, stops `exante_expectation()` with an error
#' instead of passing as a value of zero. [execute()] stops with an error on
#' the weight of such a unit in the same way.
#'
#' Panels and occasions are assigned by [execute()] and are not part of a
#' design, so the value is that of the whole selection. The weights of an
#' occasion also include the activation of its panels, as described in
#' [panel_assignment], so they need not equal one over this value.
#'
#' With a phase-1 sample as `frame`, the inclusion probabilities or expected
#' hits are conditional on that sample. The phase-2 weights also include the
#' phase-1 weights, so they need not equal one over this value.
#'
#' At a stage with `reserve` in [draw()], the value is the probability of the
#' whole list, the main sample and its reserve, as recorded in `.weight_k`.
#' In a pool large enough for the whole list, the share of the main sample is
#' `n / (n + reserve)`.
#'
#' [frame_summary()] reports the pools and the values resolved by a design,
#' at the resolution kept in the digest, and returns no unit rows when the
#' digest has a quantile summary.
#'
#' # Approximate probabilities
#'
#' `pps_sps`, `pps_pareto` and registered methods that declare approximate
#' probabilities stop with an error by default. With
#' `allow_approximate = TRUE`, their targets are returned and multiplied
#' across stages. The whole result is labeled `"approximate"` if any stage
#' has approximate probabilities, including the rows selected with certainty.
#' Estimators that use these targets need not be design-unbiased. Methods
#' that declare `"unknown"` probabilities are not supported, even with this
#' option.
#'
#' # Designs not supported
#'
#' `exante_expectation()` stops with an error on a method whose registered
#' probabilities are `"unknown"`, and on a design with several registers, one
#' per stage, because the product is computed along the rows of one register
#' and the rows of two registers do not correspond. `allow_approximate`
#' does not change the first case. With `on_capped = "error"` in [draw()],
#' `exante_expectation()` stops with an error if a pool contains fewer units
#' than the requested sample size, as [execute()] does.
#'
#' @param design A `sampling_design` with a complete [draw()] on every stage.
#' @param frame The register, a data frame.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param key The column of `frame` that identifies the population unit, bare
#'   or as `.data[[v]]`, or several columns with `c()` that identify it
#'   together, such as `c(region, ea_id)`. It must identify each row once, and
#'   no key column can be named `expectation`, `expectation_kind` or
#'   `expectation_quality`.
#' @param allow_approximate Logical, default `FALSE`. Set to `TRUE` to accept
#'   approximate probability targets, with the limitations given in the
#'   section on approximate probabilities.
#'
#' @return A tibble with the key columns, `expectation`, `expectation_kind`
#'   and `expectation_quality` (`"exact"` or `"approximate"`), one row per
#'   unit in the order of the register. `expectation_kind` is
#'   `"expected_hits"` when a stage of the design can select a unit more than
#'   once, and `"inclusion_probability"` otherwise. It is the same on every
#'   row. `expectation_quality` is the least exact `probabilities` value over
#'   the stages, as reported for each stage by [frame_summary()].
#'
#' @references
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' @examples
#' ## Expected values of a single-stage PPS design
#' register <- data.frame(
#'   person_id = 1:40,
#'   size = rep(c(2, 5, 3, 8), times = 10),
#'   block = rep(1:8, each = 5),
#'   block_pop = rep(c(10, 10, 10, 10, 10, 10, 10, 130), each = 5)
#' )
#'
#' design <- sampling_design() |>
#'   draw(n = 10, method = "pps_brewer", mos = size)
#'
#' head(exante_expectation(design, register, key = person_id))
#'
#' # The sample of the design has the same values, as 1 / .weight.
#' sample <- execute(design, register, seed = 1)
#' resolved <- exante_expectation(design, register, key = person_id)
#' all.equal(
#'   resolved$expectation[match(sample$person_id, resolved$person_id)],
#'   1 / sample$.weight
#' )
#'
#' ## Four blocks drawn with replacement, then two persons in each hit
#' # A block can be hit more than once, so the values are expected hits, and
#' # those of the large block exceed one.
#' two_stage <- sampling_design() |>
#'   add_stage("Blocks") |>
#'   cluster_by(block) |>
#'   draw(n = 4, method = "pps_multinomial", mos = block_pop) |>
#'   add_stage("Persons") |>
#'   draw(n = 2)
#'
#' hits <- exante_expectation(two_stage, register, key = person_id)
#' unique(hits$expectation_kind)
#' range(hits$expectation)
#'
#' # The values sum to the sample size, four hits of two persons.
#' sum(hits$expectation)
#'
#' @seealso [exante_overlaps()] for resolving a whole stack,
#'   [compare_designs()] for comparing two designs on these values,
#'   [frame_summary()] for the pool-level report
#'
#' @family multiple frames
#' @export
exante_expectation <- function(
  design,
  frame,
  ...,
  key,
  allow_approximate = FALSE
) {
  check_keyword_args(enquos(...), c("key", "allow_approximate"))
  key_col <- parse_frame_key(
    rlang::enquo(key),
    class = "samplyr_error_exante_key",
    why = c(
      "i" = "The key identifies each unit of {.arg frame} in the result, one
             row per unit.",
      "i" = "Use a bare column of {.arg frame} with one value per row, or
             {.code c()} of columns that identify each row together."
    )
  )
  generated <- c("expectation", "expectation_kind", "expectation_quality")
  taken <- intersect(key_col, generated)
  if (length(taken) > 0L) {
    abort_samplyr(
      "{.arg key} must not be named {.field {taken}}.",
      class = "samplyr_error_exante_key"
    )
  }
  resolved <- resolve_exante_expectation(
    design,
    frame,
    key_col,
    allow_approximate = allow_approximate
  )
  result <- resolved$keys
  result$expectation <- resolved$expectation
  result$expectation_kind <- rep(
    resolved$expectation_kind,
    nrow(resolved$keys)
  )
  result$expectation_quality <- rep(
    resolved$expectation_quality,
    nrow(resolved$keys)
  )
  result
}

#' The compound expectation of every row of one register
#'
#' Returns the key values and the expectations separately, so the callers
#' that join on the key do not split the column name again.
#' @noRd
resolve_exante_expectation <- function(
  design,
  frame,
  key_col,
  frame_label = NULL,
  allow_approximate = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  check_exante_design_complete(design, call = call)
  quality <- exante_expectation_quality(design, allow_approximate, call = call)
  walked <- resolve_exante_register(
    design,
    frame,
    key_col,
    frame_label = frame_label,
    call = call
  )

  n_rows <- nrow(walked$register)
  expectation <- rep(1, n_rows)
  log_sum <- numeric(n_rows)
  stage_chances <- lapply(walked$stages, exante_stage_chances, n_rows = n_rows)
  stage_certain <- lapply(seq_along(walked$stages), function(k) {
    exante_stage_certainty(
      walked$stages[[k]],
      walked$design$stages[[k]]$draw_spec,
      n_rows
    )
  })
  for (chance in stage_chances) {
    expectation <- expectation * chance
    log_sum <- log_sum + log(chance)
  }
  # A product of positive values outside the normal range of a double would
  # read as zero, or lose most of its digits.
  small <- which(expectation < .Machine$double.xmin & is.finite(log_sum))
  if (length(small) > 0L) {
    expectation[small] <- exp(log_sum[small])
    lost <- sum(expectation[small] < .Machine$double.xmin)
    if (lost > 0L) {
      abort_samplyr(
        c(
          "The expectations of {lost} unit{?s} cannot be stored as a number.",
          "x" = "The value of the unit is positive at every stage, and the
                 product is below the smallest normal double.",
          "i" = "Check the measures of size and the rates that give a unit such
                 a small value."
        ),
        class = "samplyr_error_exante_unsupported",
        call = call
      )
    }
  }

  list(
    keys = walked$keys,
    expectation = expectation,
    stage_chances = stage_chances,
    stage_certain = stage_certain,
    register = walked$register,
    expectation_kind = design_expectation_kind(design),
    expectation_quality = quality
  )
}

#' Whether a design's expectations are probabilities or expected hits
#'
#' Decided by the methods of the design, never by the values: one stage
#' that can hit a unit more than once makes every value an expected number
#' of rows.
#' @noRd
design_expectation_kind <- function(
  design,
  stages = seq_along(design$stages)
) {
  multi_hit <- vapply(
    design$stages[stages],
    function(s) is_multi_hit_method(s$draw_spec),
    logical(1)
  )
  if (any(multi_hit)) "expected_hits" else "inclusion_probability"
}

#' Every stage's pools on one register, resolved without drawing
#'
#' The walk `exante_expectation()` and `compare_designs()` share. Returns
#' the register, its keys, the design with its cluster nesting resolved, the
#' effective frame of each stage, and what `resolve_exante_pools()` returns
#' for each stage.
#' @noRd
resolve_exante_register <- function(
  design,
  frame,
  key_col,
  frame_label = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  supplied <- normalize_frame_input(frame, call = call)
  if (supplied$n_supplied > 1L) {
    abort_samplyr(
      c(
        "{.fn exante_expectation} accepts one register.",
        "x" = "{supplied$n_supplied} were given, one per stage.",
        "i" = "The expectation is the product of the stage values along the
               rows of a register, and the rows of two registers do not
               correspond."
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  check_frames_executable(
    supplied$frames,
    labels = supplied$labels,
    allow_generated = FALSE,
    allow_stripped = FALSE,
    require_rows = FALSE,
    call = call
  )

  register <- supplied$frames[[1]]
  keys <- check_exante_key(register, key_col, frame_label, call = call)

  scheduled <- exante_schedule(design, supplied$frames, NULL, call = call)
  schedule <- scheduled$schedule
  design <- scheduled$design
  validate_certainty_bridge(design, schedule, call = call)
  effective <- exante_stage_frames(
    design,
    schedule,
    register,
    length(design$stages),
    call = call
  )
  schedule <- effective$schedule
  stage_frames <- effective$stage_frames
  frames_by_stage <- effective$by_stage
  # An empty register has no pools, so the strata of a sample size are not read.
  if (nrow(register) == 0L) {
    return(list(
      design = design,
      register = register,
      keys = keys,
      frames = frames_by_stage,
      stages = vector("list", length(design$stages))
    ))
  }
  # A design that execute() rejects on this frame has no expectations.
  check_schedule_strata_known(schedule, stage_frames, design, call = call)
  refuse_capped_stages(
    design,
    seq_along(frames_by_stage),
    frames_by_stage,
    call = call
  )

  stages <- vector("list", length(design$stages))
  registry <- NULL
  for (stage_idx in seq_along(design$stages)) {
    stage_frame <- frames_by_stage[[stage_idx]]
    resolved <- with_exante_stage_errors(
      resolve_exante_pools(design, stage_idx, stage_frame, registry),
      stage_idx,
      call = call
    )
    stages[[stage_idx]] <- resolved
    registry <- exante_parent_registry(resolved)
  }

  list(
    design = design,
    register = register,
    keys = keys,
    frames = frames_by_stage,
    stages = stages
  )
}

#' Compound expectations inherit the weakest stage's probability contract
#' @noRd
exante_expectation_quality <- function(
  design,
  allow_approximate,
  call = caller_env()
) {
  check_exante_approximate_arg(allow_approximate, call = call)
  quality <- vapply(
    design$stages,
    function(s) {
      s$draw_spec$method_probabilities %||%
        builtin_method_probabilities(s$draw_spec$method) %||%
        "unknown"
    },
    character(1)
  )
  if (any(!quality %in% c("exact", "approximate"))) {
    abort_samplyr(
      "The design uses a method that declares unknown probabilities.",
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  if (any(quality == "approximate") && !allow_approximate) {
    abort_samplyr(
      c(
        "The design gives approximate targets, not exact inclusion
         probabilities or expected hits.",
        "i" = "Set {.code allow_approximate = TRUE} to accept these targets.
               Estimates that use them need not be design-unbiased."
      ),
      class = "samplyr_error_exante_approximate",
      call = call
    )
  }
  if (any(quality == "approximate")) "approximate" else "exact"
}

#' @noRd
check_exante_approximate_arg <- function(
  allow_approximate,
  call = caller_env()
) {
  if (
    !is.logical(allow_approximate) ||
      length(allow_approximate) != 1L ||
      is.na(allow_approximate)
  ) {
    abort_samplyr(
      "{.arg allow_approximate} must be TRUE or FALSE.",
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
}

#' @noRd
check_exante_design_complete <- function(design, call = caller_env()) {
  if (!is_sampling_design(design)) {
    abort_samplyr(
      "{.arg design} must be a {.cls sampling_design}.",
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  incomplete <- length(design$stages) == 0 ||
    any(vapply(design$stages, function(s) is_null(s$draw_spec), logical(1)))
  if (incomplete) {
    abort_samplyr(
      c(
        "The design has no complete {.fn draw} specification.",
        "i" = "Expectations are computed from the design, so every stage
               requires a {.fn draw}."
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  check_design_stage_constraints(design$stages, call = call)
  invisible(NULL)
}

#' @noRd
check_exante_key <- function(
  register,
  key_col,
  frame_label = NULL,
  call = caller_env()
) {
  if (is_null(key_col)) {
    return(NULL)
  }
  where <- frame_label %||% "the register"
  absent <- setdiff(key_col, names(register))
  if (length(absent) > 0L) {
    abort_samplyr(
      c(
        "{.arg key} must be a column of {where}.",
        "x" = "{.field {absent}} {?is/are} not {?one/columns of it}."
      ),
      class = "samplyr_error_exante_key",
      call = call
    )
  }
  keys <- tibble::as_tibble(as.data.frame(register)[key_col])
  unknown <- !vctrs::vec_detect_complete(keys)
  if (any(unknown)) {
    abort_samplyr(
      c(
        "{.arg key} must be known for every unit of the register.",
        "x" = "{.field {key_col}} {?has/have} a missing value on
               {sum(unknown)} row{?s}."
      ),
      class = "samplyr_error_exante_key",
      call = call
    )
  }
  repeated <- vctrs::vec_duplicate_id(keys) != seq_len(nrow(keys))
  if (any(repeated)) {
    abort_samplyr(
      c(
        "{.arg key} must identify a unit once.",
        "x" = "{.field {key_col}} {?has/have} {sum(repeated)} repeated
               value{?s}.",
        "i" = "A register lists each unit of the population once, so a repeated
               key gives two rows for one unit, and its expectation would be
               ambiguous."
      ),
      class = "samplyr_error_exante_key",
      call = call
    )
  }
  keys
}

#' One value per register row, from the pools of one stage
#'
#' With one register, every row belongs to a pool at every stage, because the
#' parent groups of a later stage partition the register. The initial `NA` is
#' therefore not a default. It would appear only if that property failed,
#' and an `NA` probability is visible where a `1` would claim certainty.
#' @noRd
exante_stage_chances <- function(resolved, n_rows) {
  chances <- rep(NA_real_, n_rows)
  for (pool in resolved$pools) {
    chances[pool$rows] <- pool$chance[pool$row_units]
  }
  chances
}

#' Which rows of a register are selected with certainty at a stage
#'
#' By the rule of the digest: an inclusion probability of one is certainty,
#' and an expected number of hits of one is not, so at a stage drawn with
#' replacement only the units of the declared certainty rule are selected
#' with certainty.
#' @noRd
exante_stage_certainty <- function(resolved, draw_spec, n_rows) {
  flags <- rep(FALSE, n_rows)
  kind <- if (is_multi_hit_method(draw_spec)) {
    "expected_hits"
  } else {
    "inclusion_probability"
  }
  for (pool in resolved$pools) {
    certain <- unit_certainty_flags(
      kind,
      pool$chance,
      draw_spec,
      list(pool$certain),
      length(pool$chance)
    )
    flags[pool$rows] <- certain[pool$row_units] %in% TRUE
  }
  flags
}

#' The parent identity the next stage groups by
#'
#' `resolve_exante_pools()` maps a row to its parent through the ancestry key
#' of the stage being built, so what has to be registered is one id per
#' cluster key of the stage just resolved.
#' @noRd
exante_parent_registry <- function(resolved) {
  if (!resolved$is_cluster) {
    return(NULL)
  }
  keys <- unlist(lapply(resolved$pools, function(p) p$keys), use.names = FALSE)
  setNames(seq_along(keys), keys)
}

## Resolving a whole stack

#' Compute the overlap values from the frame registers
#'
#' @description
#' `exante_overlaps()` specifies the `overlaps` argument of [stack_frames()]
#' by giving the register of each frame. `stack_frames()` then computes, from
#' the design of each component, the inclusion probability of every sampled
#' unit in every frame, including the frames from which the unit was not
#' selected. The expected multiple-frame estimator requires these values,
#' and a sample does not contain them for the other frames.
#'
#' To supply the values as columns of the samples, use [declared_overlaps()].
#'
#' @details
#' The values are computed with [exante_expectation()], on the stages that
#' the component has executed. For a frame drawn with replacement or with
#' minimum replacement, the value is the expected number of hits of the unit
#' in that frame, which can exceed 1. A member of a frame with inclusion
#' probability 0 in that frame, such as a unit of size zero, has value 0.
#'
#' For the units selected from a frame, the value computed in that frame
#' must equal `1 / .weight`, or `stack_frames()` stops with an error. This
#' check does not show that approximate targets are exact. A component that
#' is an occasion of a rotating sample fails it when the activation of its
#' panels changed its weights. Stack the master sample instead, for estimates
#' of the master sample. A stack exported with
#' [`as_svydesign()`][as_svydesign.frame_stack()] or
#' [`as_svrepdesign()`][as_svrepdesign.frame_stack()] must contain no
#' occasion, because an occasion is a two-phase sample, so declaring its
#' values with [declared_overlaps()] gives a stack that cannot be exported.
#'
#' @section Checks of the registers:
#' `stack_frames()` compares each register with the frame digest of its
#' component.
#'
#' - A register identical to the frame used by [execute()], in content and
#'   row order, is verified unit by unit.
#' - If the row count, a design column, a selection pool or a first-order
#'   value differs, `stack_frames()` stops with an error.
#' - A register with reordered rows or extra columns, with the same pools
#'   and values, gives the warning `samplyr_warning_register_unverified`,
#'   because the digest contains no unit keys. The warning is not given when
#'   the design of the frame uses no frame column, as with simple random
#'   sampling without strata.
#' - A component without a usable frame digest gives the same warning.
#'
#' After this warning, [`as_svydesign()`][as_svydesign.frame_stack()] and
#' [`as_svrepdesign()`][as_svrepdesign.frame_stack()] stop with an error for
#' `estimator = "expected"` on the stack, because that estimator uses the
#' values of all units of the register, selected or not.
#'
#' @param frames A named list of population registers, one data frame per
#'   component of the stack, with the names of the components. A register
#'   must list every member of its frame, and every unit it lists must be
#'   flagged as a member of that frame. Pass the frame used by [execute()],
#'   in its original row order, so that it is verified unit by unit.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param by A named character vector that maps the key columns of the stack
#'   to the register columns, in the direction of a join:
#'   `by = c(person_id = "person_id")`, or one element per column of a
#'   compound key, `by = c(region = "region", ea_id = "ea")`. The register
#'   column must identify the same unit as the key column, including the
#'   units selected only from another frame.
#' @param allow_approximate Logical, default `FALSE`. Set to `TRUE` to accept
#'   approximate probability targets. The expected estimator is then not
#'   necessarily design-unbiased. See [exante_expectation()] for the methods
#'   concerned.
#'
#' @return An object of class `samplyr_exante_overlap_spec`, passed as
#'   `overlaps` to [stack_frames()], which computes the values. The stack
#'   records in its `overlaps` attribute two named vectors with one element
#'   per frame, `expectation_quality` and `expectation_kind`.
#'   [`as_svydesign()`][as_svydesign.frame_stack()] and
#'   [`as_svrepdesign()`][as_svrepdesign.frame_stack()] store the first in the
#'   attribute `samplyr_overlap_expectation_quality` of the survey design.
#'
#' @examples
#' ## Two registers of one population
#' # Persons 1 to 40 are in register a, persons 21 to 60 in register b.
#' population <- data.frame(
#'   id = 1:60,
#'   in_a = 1:60 <= 40,
#'   in_b = 1:60 > 20,
#'   y = 1:60
#' )
#' register_a <- population[population$in_a, ]
#' register_b <- population[population$in_b, ]
#'
#' a <- sampling_design() |> draw(n = 10) |> execute(register_a, seed = 1)
#' b <- sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2)
#'
#' stack <- stack_frames(
#'   a = a,
#'   b = b,
#'   membership = c(a = "in_a", b = "in_b"),
#'   key = id,
#'   overlaps = exante_overlaps(
#'     frames = list(a = register_a, b = register_b),
#'     by = c(id = "id")
#'   )
#' )
#' stack
#'
#' # The expected estimator weights a person in both registers by
#' # 1 / (10 / 40 + 20 / 40) = 4 / 3, in a alone by 4 and in b alone by 2.
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   survey::svytotal(~y, as_svydesign(stack, estimator = "expected"))
#' }
#' sum(population$y)
#'
#' @seealso [exante_expectation()] for one register, [declared_overlaps()]
#'   to supply the values as columns
#'
#' @family multiple frames
#' @export
exante_overlaps <- function(frames, ..., by, allow_approximate = FALSE) {
  check_keyword_args(enquos(...), c("by", "allow_approximate"))
  check_exante_approximate_arg(allow_approximate)
  if (missing(by)) {
    abort_samplyr(
      c(
        "{.arg by} must be given.",
        "i" = "Map each key column of the stack to a register column, as in a
               join: {.code by = c(key_column = \"register_column\")}.",
        "i" = "{.fn exante_overlaps} does not infer {.arg by} from column
               names that the samples and the registers share."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  if (
    !is.list(frames) ||
      length(frames) == 0L ||
      is_null(names(frames)) ||
      !all(nzchar(names(frames))) ||
      !all(vapply(frames, is.data.frame, logical(1)))
  ) {
    abort_samplyr(
      c(
        "{.arg frames} must be a named list of registers, one per frame.",
        "i" = "For example, {.code frames = list(area = area_register, list =
               list_register)}."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  if (anyNA(names(frames)) || anyDuplicated(names(frames)) > 0L) {
    named <- names(frames)[!is.na(names(frames))]
    abort_samplyr(
      c(
        "Each register in {.arg frames} must have a different name.",
        "x" = if (anyNA(names(frames))) {
          "A register has a missing name."
        } else {
          "The name{?s} {.val {unique(named[duplicated(named)])}} {?is/are}
           given to more than one register."
        },
        "i" = "The name of a register identifies the frame, and the values
               are computed from the design of the component of that frame."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  if (
    !is.character(by) ||
      length(by) == 0L ||
      is_null(names(by)) ||
      !all(nzchar(names(by))) ||
      anyNA(by) ||
      !all(nzchar(by)) ||
      anyDuplicated(names(by)) > 0L ||
      anyDuplicated(unname(by)) > 0L
  ) {
    abort_samplyr(
      c(
        "{.arg by} must be a named character vector with one element per key
         column of the stack, each mapped to a different register column.",
        "i" = "Map each key column to a register column, as in a join:
               {.code by = c(key_column = \"register_column\")}, or
               {.code by = c(region = \"region\", ea_id = \"ea\")} for a
               key of two columns."
      ),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }

  structure(
    list(
      scale = "probabilities",
      frames = frames,
      by = by,
      allow_approximate = allow_approximate
    ),
    class = "samplyr_exante_overlap_spec"
  )
}

#' @noRd
is_exante_overlap_spec <- function(x) {
  inherits(x, "samplyr_exante_overlap_spec")
}

#' Turn a resolution request into the matrices the estimator reads
#'
#' The values of each register are computed once, from the design of the
#' component of that frame, and then read for every component. A unit
#' selected from frame A thus gets its value in frame B from the design of B,
#' which the expected estimator requires and a sample of A does not contain.
#' @noRd
resolve_exante_overlaps <- function(
  samples,
  spec,
  membership,
  key,
  call = caller_env()
) {
  frames <- names(samples)
  extra <- setdiff(names(spec$frames), frames)
  absent <- setdiff(frames, names(spec$frames))
  if (length(extra) > 0 || length(absent) > 0) {
    abort_samplyr(
      c(
        "{.arg frames} of {.fn exante_overlaps} must contain one register
         for each component of the stack.",
        if (length(absent) > 0) {
          c("x" = "No register is given for {.val {absent}}.")
        },
        if (length(extra) > 0) {
          c(
            "x" = "The stack has no {cli::qty(length(extra))}component{?s}
                   named {.val {extra}}."
          )
        }
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  if (!setequal(names(spec$by), key) || length(spec$by) != length(key)) {
    mapping <- paste(deparse(stats::setNames(key, key), 500L), collapse = "")
    abort_samplyr(
      c(
        "The names of {.arg by} must be the key columns of the stack.",
        "x" = "The key is {.field {key}}, and the names of {.arg by} are
               {.field {names(spec$by)}}.",
        "i" = "{.fn stack_frames} joins each register to the samples on the
               key, for example with {.code by = {mapping}} when the
               register columns have the names of the key columns."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  key_col <- names(spec$by)
  register_col <- unname(spec$by)

  status <- vapply(
    frames,
    function(nm) {
      check_register_record(samples[[nm]], spec$frames[[nm]], nm, call)
    },
    character(1)
  )
  unverified <- status == "unverified"
  resolved <- lapply(frames, function(nm) {
    resolve_exante_expectation(
      executed_design(samples[[nm]]),
      spec$frames[[nm]],
      register_col,
      frame_label = paste0("the register for frame \"", nm, "\""),
      allow_approximate = spec$allow_approximate %||% FALSE,
      call = call
    )
  })
  names(resolved) <- frames
  check_overlap_key_types(samples, resolved, key_col, register_col, call)

  matrices <- lapply(frames, function(nm) {
    component <- samples[[nm]]
    member <- frame_component_membership(component, membership)
    values <- lapply(frames, function(q) {
      unit_keys <- stats::setNames(
        as.data.frame(component)[key_col],
        register_col
      )
      position <- vctrs::vec_match(unit_keys, resolved[[q]]$keys)
      unresolved <- member[, q] & is.na(position)
      if (any(unresolved)) {
        abort_samplyr(
          c(
            "The register of a frame must list every member of that frame.",
            "x" = "{sum(unresolved)} row{?s} of {.val {nm}}
                   {cli::qty(sum(unresolved))}{?has a unit/have units} flagged
                   as {?a member/members} of {.val {q}} in
                   {.field {membership[[q]]}} and missing from the register of
                   {.val {q}}.",
            "i" = "{.fn stack_frames} computes the values of a frame from its
                   register."
          ),
          class = "samplyr_error_stack_frames_overlaps",
          call = call
        )
      }
      listed <- !member[, q] & !is.na(position)
      if (any(listed)) {
        abort_samplyr(
          c(
            "Every unit listed in the register of a frame must be a member
             of that frame.",
            "x" = "{sum(listed)} row{?s} of {.val {nm}}
                   {cli::qty(sum(listed))}{?has a unit/have units} not flagged
                   as {?a member/members} of {.val {q}} in
                   {.field {membership[[q]]}} and listed in the register of
                   {.val {q}}.",
            "i" = "A unit listed in a register is a member of the frame, even
                   when its inclusion probability in that frame is 0."
          ),
          class = "samplyr_error_stack_frames_overlaps",
          call = call
        )
      }
      ifelse(member[, q], resolved[[q]]$expectation[position], 0)
    })
    column_matrix(values, nrow(component), frames)
  })
  names(matrices) <- frames

  # Check the own-frame values against the weights of the execution.
  for (nm in frames) {
    check_exante_diagonal(samples[[nm]], matrices[[nm]][, nm], nm, call = call)
    check_overlap_totals(matrices[[nm]], nm, call = call)
  }
  # Warn only after every check of the registers has passed.
  if (any(unverified)) {
    warn_samplyr(
      c(
        "{.fn stack_frames} could not check the register{?s} of
         {.val {frames[unverified]}} unit by unit against the frame used by
         {.fn execute}.",
        "x" = "{cli::qty(sum(unverified))}{?The register differs/The registers
               differ} from the recorded frame in columns or row order, and
               the selection pools and first-order values match.",
        "i" = "The frame digest contains no unit keys. A register with
               reordered rows or added columns cannot be distinguished from
               one in which keys or design values were exchanged between units
               not selected.",
        "i" = "{.fn as_svydesign} and {.fn as_svrepdesign} stop with an error
               for {.code estimator = \"expected\"} on this stack. Pass the
               frame used by {.fn execute} to check the register unit by unit."
      ),
      class = "samplyr_warning_register_unverified",
      call = call
    )
  }

  out <- new_resolved_overlaps(
    matrices,
    n_uncovered = register_uncovered_count(resolved, register_col),
    register_status = status,
    expectation_quality = vapply(
      resolved,
      function(x) x$expectation_quality,
      character(1)
    ),
    expectation_kind = vapply(
      resolved,
      function(x) x$expectation_kind,
      character(1)
    )
  )
  attr(out, "prn_registers") <- list(
    prns = lapply(stats::setNames(frames, frames), function(nm) {
      register_stage_prns(samples[[nm]], resolved[[nm]], register_col, key_col)
    }),
    exact = stats::setNames(status == "exact", frames)
  )
  out
}

#' The PRN each register unit faced a random selection on
#'
#' A unit is drawn on a stage's PRN only when the component executed that
#' stage and the unit faced a random selection there: a positive probability
#' and no certainty, read by `exante_stage_certainty()`. A certainty or a unit
#' of size zero is not drawn on it.
#' @return A data frame of the key columns, named `key_col`, and `.prn`, or
#'   NULL when no such unit exists.
#' @noRd
register_stage_prns <- function(sample, resolved, register_col, key_col) {
  design <- get_design(sample)
  keys <- vctrs::new_data_frame(
    stats::setNames(.subset(resolved$keys, register_col), key_col)
  )
  out <- list()
  for (k in get_stages_executed(sample)) {
    col <- design$stages[[k]]$draw_spec$prn
    value <- if (!is_null(col)) resolved$register[[col]]
    chance <- resolved$stage_chances[[k]]
    if (!is.numeric(value) || is_null(chance)) {
      next
    }
    drawn <- !is.na(chance) & chance > 0 & !resolved$stage_certain[[k]]
    out <- c(
      out,
      list(vctrs::new_data_frame(c(
        vctrs::vec_slice(keys, drawn),
        list(.prn = value[drawn])
      )))
    )
  }
  if (length(out) > 0L) vctrs::vec_unique(vctrs::vec_rbind(!!!out))
}

#' Stop on a register that is not the frame used to execute its component
#'
#' A register contains the values of the units not selected by its component,
#' which the weights of the component cannot check. The reference is the
#' frame digest of the component: its design columns, row count and role
#' fingerprint, then, when the fingerprint differs, its pools and values.
#' The frame used by execute(), by its exact fingerprint, is checked
#' completely. Any other register with the same pools and values is returned
#' as unverified, because pools and values compared as sets cannot match a
#' key to its value.
#' @return `"exact"` for the frame used by execute(), `"unverified"` when
#'   the register could not be checked unit by unit, `"chances"` when the
#'   values depend on no column, and `"unchecked"` without a usable digest.
#'   Only an exact register validates the columns that the values do not
#'   depend on, such as a PRN.
#' @noRd
check_register_record <- function(component, register, frame, call) {
  digest <- get_frame_digest(component)
  usable <- is.data.frame(register) &&
    !is_null(digest) &&
    !identical(digest$status, "invalidated") &&
    length(digest$frames) == 1L
  if (!usable) {
    warn_samplyr(
      c(
        "{.fn stack_frames} could not check the register of {.val {frame}}
         against the frame used by {.fn execute}.",
        "x" = "The sample of {.val {frame}} has no usable frame digest.",
        "i" = "A frame digest is usable when the sample was executed on one
               frame, without {.code frame_digest = \"none\"}, and has not
               been modified since.",
        "i" = "The values are computed from the register as supplied.
               {.fn as_svydesign} and {.fn as_svrepdesign} stop with an error
               for {.code estimator = \"expected\"} on this stack."
      ),
      class = "samplyr_warning_register_unverified",
      call = call
    )
    return("unchecked")
  }
  design <- executed_design(component)
  stages <- get_stages_executed(component)
  record <- digest$frames[[1]]
  # The frame used by execute(), every column and row: keys tied to values.
  if (
    !is_null(record$fingerprint_exact) &&
      identical(record$fingerprint_exact, frame_content_hash(register))
  ) {
    return("exact")
  }
  problem <- frame_record_problem(
    record,
    register,
    differs = function() {
      joint_frame_difference(
        digest,
        design,
        register,
        1L,
        stages,
        order_matters = FALSE
      )
    }
  )
  if (!is_null(problem)) {
    abort_samplyr(
      c(
        "The register of {.val {frame}} must be the frame used by
         {.fn execute} for that sample.",
        "x" = problem,
        "i" = "The expected estimator is computed from the values of all
               units of the register, selected or not, so a design value
               changed on a unit not selected changes the estimate.",
        "i" = "Pass the frame used by {.fn execute}."
      ),
      class = "samplyr_error_register_mismatch",
      call = call
    )
  }
  # Pools and values compared as sets cannot tie a key to its value, unless
  # the values depend on no column.
  if (is_null(record$fingerprint_roles)) "chances" else "unverified"
}

#' The number of register units with probability 0 in every frame
#'
#' A unit whose values sum to zero over the frames cannot be selected, so it
#' is outside the population covered by the expected estimator.
#' @noRd
register_uncovered_count <- function(resolved, register_col) {
  keys <- vctrs::vec_rbind(
    !!!lapply(unname(resolved), function(r) {
      r$keys[register_col]
    })
  )
  chance <- unlist(lapply(unname(resolved), function(r) r$expectation))
  unit <- vctrs::vec_group_id(keys)
  total <- tapply(chance, unit, sum)
  sum(total <= 0)
}

#' The design of a sample, cut to the stages it executed
#'
#' The weights of a partial sample include the stages it executed only, so
#' its values in the registers are computed on those stages.
#' @noRd
executed_design <- function(sample) {
  design <- get_design(sample)
  design$stages <- design$stages[seq_len(max(get_stages_executed(sample)))]
  design
}

#' Stop on a register whose key type is not compatible with the stack key
#' @noRd
check_overlap_key_types <- function(
  samples,
  resolved,
  key_col,
  register_col,
  call = caller_env()
) {
  for (i in seq_along(key_col)) {
    stack_value <- vctrs::vec_ptype_common(
      !!!lapply(unname(samples), function(s) s[[key_col[[i]]]])
    )
    for (q in names(resolved)) {
      register_value <- resolved[[q]]$keys[[register_col[[i]]]]
      compatible <- tryCatch(
        {
          vctrs::vec_ptype2(stack_value, register_value)
          TRUE
        },
        error = function(e) FALSE
      )
      if (compatible) {
        next
      }
      abort_samplyr(
        c(
          "Column {.field {register_col[[i]]}} of the register of {.val {q}}
           must have a type compatible with the key column
           {.field {key_col[[i]]}} of the stack.",
          "x" = "{.field {register_col[[i]]}} is
                 {.cls {vctrs::vec_ptype_full(register_value)}} in the
                 register, and {.field {key_col[[i]]}} is
                 {.cls {vctrs::vec_ptype_full(stack_value)}} in the stack.",
          "i" = "Check that {.arg by} maps {.field {key_col[[i]]}} to the
                 register column that contains the same identifier.",
          "i" = "Pass the frame used by {.fn execute} for {.val {q}}, in which
                 the key has the type of the samples."
        ),
        class = "samplyr_error_stack_frames_overlaps",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' The resolved form of an overlap declaration
#'
#' A class, so readers test what the object is rather than whether `cols` is
#' absent. `cols` stays `NULL` so nothing that reads it has to change.
#' @noRd
new_resolved_overlaps <- function(
  matrices,
  expectation_quality = NULL,
  expectation_kind = NULL,
  n_uncovered = 0L,
  register_status = NULL
) {
  structure(
    list(
      scale = "probabilities",
      cols = NULL,
      resolved = matrices,
      n_uncovered = as.integer(n_uncovered),
      expectation_quality = expectation_quality,
      expectation_kind = expectation_kind,
      register_status = register_status
    ),
    class = "samplyr_resolved_overlaps"
  )
}

#' @noRd
check_exante_diagonal <- function(
  component,
  resolved,
  frame,
  call = caller_env()
) {
  realized <- 1 / component[[".weight"]]
  gap <- own_frame_disagreement(resolved, realized)
  if (!is_null(gap)) {
    # The weights of an occasion include its activation, absent from a register.
    cause <- if (is_null(sample_occasion(component))) {
      c(
        "i" = "The register of a frame must be the frame used by
               {.fn execute} for its component."
      )
    } else {
      occasion <- sample_occasion_phrase(component)
      c(
        "i" = "{.val {frame}} is the occasion at {occasion} of a master
               sample. Its weights include the activation of its panels, and
               the values computed from the registers are those of the
               master.",
        "i" = "Stack the master for estimates of the master sample. A stack
               exported with {.fn as_svydesign} or {.fn as_svrepdesign} must
               contain no occasion, because an occasion is a two-phase
               sample."
      )
    }
    abort_samplyr(
      c(
        "For the units selected from a frame, the values computed from the
         register of that frame must equal {.code 1 / .weight}.",
        "x" = "{gap$n} row{?s} of {.val {frame}}
               {cli::qty(gap$n)}{?differs/differ}.",
        "i" = "Row with the largest relative difference:
               {.val {signif(gap$supplied, 6)}} computed,
               {.val {signif(gap$realized, 6)}} from {.code 1 / .weight}.",
        cause
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}
