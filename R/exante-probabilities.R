## Selection probabilities and explicitly accepted approximate targets

# Resolve cross-frame chances with execution's allocation machinery.
# Frame digests cannot serve because they may bin chances under internal keys.

#' Selection probabilities a design would give a register, without drawing
#'
#' @description
#' Returns the probability that each unit of a register would be selected,
#' computed from the design rather than observed from a sample. It draws no
#' random numbers, and it needs no execution.
#' By default, every stage must supply exact inclusion probabilities.
#' Approximate targets require `allow_approximate = TRUE` and are labeled
#' in the result.
#'
#' The intended use is a survey covering one population through several
#' registers, where the expected multiple-frame estimator needs a unit's chance in
#' the frames it was *not* selected from. See [exante_overlaps()], which
#' resolves those chances for a whole [stack_frames()] collection.
#'
#' @details
#' The probability is compounded across stages: for a two-stage design it is
#' the chance the unit's cluster is selected times the chance the unit is
#' selected within it. The stage-by-stage quantities come from the same
#' allocation and chance resolvers execution uses, so a sample's own weights
#' reproduce these numbers exactly. Agreement with weights verifies that the
#' same targets were used. It does not establish that approximate targets are
#' the method's actual inclusion probabilities.
#'
#' ## Approximate probabilities
#'
#' `pps_sps` and `pps_pareto`, and custom methods declaring approximate
#' probabilities, are refused by default. With `allow_approximate = TRUE`,
#' their targets are returned and compounded across stages. The whole result
#' is labeled `"approximate"` if any stage has this probability contract,
#' including rows selected with certainty. Estimators using these targets
#' need not be design-unbiased. Methods declaring `"unknown"` probabilities
#' remain unsupported even with this opt-in.
#'
#' ## What it refuses
#'
#' A with-replacement or minimum-replacement stage, because the quantity there
#' is an expected number of hits rather than an inclusion probability, and a
#' method whose registered probabilities are `"unknown"`. It also refuses a
#' design given several registers, one per stage: the compounding runs along
#' the rows of one register and there is no correspondence between the rows of
#' two. A stage that sets `on_capped = "error"` in [draw()] and has a candidate
#' pool smaller than its take cannot be executed on the frame, so it is refused
#' with `samplyr_error_size_capped`, as [execute()] refuses it.
#'
#' At a stage that sets `reserve` in [draw()], the probability is the chance
#' of the whole list, the take plus its reserve, as `.weight_k` records it.
#' The take's share of it is `n / (n + reserve)` in a pool large enough for
#' the whole list.
#'
#' [frame_summary()] answers a different question. It reports the pools and
#' chances a design resolves, at whatever resolution the digest retained, and
#' returns no unit rows at all where that was a quantile summary.
#'
#' @param design A `sampling_design` with a complete [draw()] on every stage.
#' @param frame The register, a data frame.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param key The column of `frame` identifying the population unit, bare,
#'   or several with `c()` that together identify it, such as
#'   `c(region, ea_id)`. It must identify each row once, and no key column
#'   can be named `probability` or `probability_quality`.
#' @param allow_approximate Logical, default `FALSE`. Explicitly accept
#'   approximate probability targets, with the limitations described above.
#'
#' @return A tibble with the key columns, `probability`, and
#'   `probability_quality` (`"exact"` or `"approximate"`), one row per unit
#'   in the register's own order. Quality reflects the weakest stage's
#'   probability contract.
#'
#' @references
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' @examples
#' register <- data.frame(
#'   person_id = 1:40,
#'   size = rep(c(2, 5, 3, 8), times = 10)
#' )
#'
#' design <- sampling_design() |>
#'   draw(n = 10, method = "pps_brewer", mos = size)
#'
#' head(exante_probabilities(design, register, key = person_id))
#'
#' # The design's own sample carries the same numbers, as 1 / .weight.
#' sample <- execute(design, register, seed = 1)
#' resolved <- exante_probabilities(design, register, key = person_id)
#' all.equal(
#'   resolved$probability[match(sample$person_id, resolved$person_id)],
#'   1 / sample$.weight
#' )
#'
#' @seealso [exante_overlaps()] for resolving a whole stack,
#'   [frame_summary()] for the pool-level report
#'
#' @family multiple frames
#' @export
exante_probabilities <- function(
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
      "i" = "It identifies each unit of {.arg frame} in the result, one row
             per unit.",
      "i" = "Use a bare column of {.arg frame} with one value per row, or
             {.code c()} of columns that together name each row."
    )
  )
  taken <- intersect(key_col, c("probability", "probability_quality"))
  if (length(taken) > 0L) {
    abort_samplyr(
      "{.arg key} must not be named probability or probability_quality.",
      class = "samplyr_error_exante_key"
    )
  }
  resolved <- resolve_exante_probabilities(
    design,
    frame,
    key_col,
    allow_approximate = allow_approximate
  )
  result <- resolved$keys
  result$probability <- resolved$probability
  result$probability_quality <- rep(
    resolved$probability_quality,
    nrow(resolved$keys)
  )
  result
}

#' The compound probability of every row of one register
#'
#' Returns the key values and the probabilities separately, so the callers
#' that join on the key do not have to take the column name apart again.
#' @noRd
resolve_exante_probabilities <- function(
  design,
  frame,
  key_col,
  frame_label = NULL,
  allow_approximate = FALSE,
  call = caller_env()
) {
  rlang::local_error_call(call)
  check_exante_design_complete(design, call = call)
  quality <- exante_probability_quality(design, allow_approximate, call = call)
  walked <- resolve_exante_register(
    design,
    frame,
    key_col,
    frame_label = frame_label,
    check_stage = check_exante_stage_resolvable,
    call = call
  )

  n_rows <- nrow(walked$register)
  probability <- rep(1, n_rows)
  for (resolved in walked$stages) {
    probability <- probability * exante_stage_chances(resolved, n_rows)
  }

  list(
    keys = walked$keys,
    probability = probability,
    probability_quality = quality
  )
}

#' Every stage's pools on one register, resolved without drawing
#'
#' The walk `exante_probabilities()` and `compare_designs()` share. Returns
#' the register, its keys, the design with its cluster nesting resolved, the
#' effective frame of each stage, and what `resolve_exante_pools()` returns
#' for each stage. `check_stage` runs on each stage as soon as it is
#' resolved, before the next one is attempted.
#' @noRd
resolve_exante_register <- function(
  design,
  frame,
  key_col,
  frame_label = NULL,
  check_stage = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  supplied <- normalize_frame_input(frame, call = call)
  if (supplied$n_supplied > 1L) {
    abort_samplyr(
      c(
        "{.fn exante_probabilities} resolves one register.",
        "x" = "{supplied$n_supplied} were given, one per stage.",
        "i" = "The probability is compounded along the rows of a register,
               and the rows of two registers do not correspond."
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

  schedule <- stage_frame_schedule(
    design,
    supplied$frames,
    stages = NULL,
    executed = NULL,
    call = call
  )
  design <- resolve_cluster_nesting(design, schedule$entries)
  validate_certainty_bridge(design, schedule, call = call)
  stage_frames <- effective_register_frames(schedule, design, call = call)
  frames_by_stage <- vector("list", length(design$stages))
  for (i in seq_along(schedule$entries)) {
    frames_by_stage[[schedule$entries[[i]]$stage]] <- stage_frames[[i]]
  }
  check_exante_stage_frames(design, frames_by_stage, call = call)
  # A design that refuses to execute on this frame has no probabilities.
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
    if (
      stage_idx > 1L &&
        is_multi_hit_method(design$stages[[stage_idx - 1L]]$draw_spec)
    ) {
      abort_samplyr(
        c(
          "Stage {stage_idx} cannot be resolved ex-ante.",
          "x" = "Stage {stage_idx - 1L} draws with replacement, so the
                 occurrence count of each parent cluster is random."
        ),
        class = "samplyr_error_exante_unsupported",
        call = call
      )
    }
    stage_frame <- frames_by_stage[[stage_idx]]
    resolved <- tryCatch(
      resolve_exante_pools(design, stage_idx, stage_frame, registry),
      error = function(e) {
        if (inherits(e, "samplyr_error")) {
          stop(e)
        }
        abort_samplyr(
          c(
            "Stage {stage_idx} has no resolvable inclusion probabilities.",
            "x" = "{conditionMessage(e)}"
          ),
          class = "samplyr_error_exante_unsupported",
          call = call
        )
      }
    )
    if (!is_null(check_stage)) {
      check_stage(resolved, stage_idx, call = call)
    }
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

#' Compound probabilities inherit the weakest stage's probability contract
#' @noRd
exante_probability_quality <- function(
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
      "The design declares unknown inclusion probabilities.",
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  if (any(quality == "approximate") && !allow_approximate) {
    abort_samplyr(
      c(
        "The design supplies approximate probability targets, not exact inclusion probabilities.",
        "i" = "Set {.code allow_approximate = TRUE} to accept these targets explicitly. Estimates using them need not be design-unbiased."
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
        "i" = "Probabilities are resolved from the design, so every stage
               needs a {.fn draw}."
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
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
  unknown <- !stats::complete.cases(keys)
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
  repeated <- duplicated(keys)
  if (any(repeated)) {
    abort_samplyr(
      c(
        "{.arg key} must identify a unit once.",
        "x" = "{.field {key_col}} repeat{?s/} {sum(repeated)} value{?s}.",
        "i" = "A register enumerates the population, so a repeated key is two
               rows for one unit and the probability would be ambiguous."
      ),
      class = "samplyr_error_exante_key",
      call = call
    )
  }
  keys
}

#' The two design properties that leave a stage with no probability to resolve
#' @noRd
check_exante_stage_resolvable <- function(
  resolved,
  stage_idx,
  call = caller_env()
) {
  if (resolved$wr) {
    abort_samplyr(
      c(
        "Stage {stage_idx} has no inclusion probabilities to resolve.",
        "x" = "It selects with replacement, so a unit's recorded chance is
               an expected number of hits.",
        "i" = "An expected hit count is not a probability and does not
               compound with one."
      ),
      class = "samplyr_error_exante_unsupported",
      call = call
    )
  }
  # Keep a guard for designs that bypassed `draw()`.
  invisible(NULL)
}

#' One chance per register row, from the pools of one stage
#'
#' With one register every row belongs to some pool, at every stage: the
#' parent groups of a later stage partition the register. The initial `NA` is
#' therefore not a default for anything, it is what would surface if that ever
#' stopped being true, and an `NA` probability is visible where a `1` would
#' quietly claim certainty.
#' @noRd
exante_stage_chances <- function(resolved, n_rows) {
  chances <- rep(NA_real_, n_rows)
  for (pool in resolved$pools) {
    chances[pool$rows] <- pool$chance[pool$row_units]
  }
  chances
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

#' Resolve overlap probabilities from the designs, instead of stating them
#'
#' @description
#' A declarative marker for [stack_frames()]'s `overlaps` argument. Instead of
#' naming columns that already hold the chance each unit had in every frame,
#' it names the registers, and samplyr resolves the chances from each
#' component's own design with [exante_probabilities()].
#'
#' This is the capability the expected multiple-frame estimator needs and that a
#' sample alone cannot supply: the probability a unit would have had in a
#' frame it was not selected from. Exact inclusion probabilities are required
#' by default. With `allow_approximate = TRUE`, approximate targets may be
#' used instead. The resulting estimator need not be design-unbiased.
#' A component's own resolved chance must equal the reciprocal of its
#' execution weight. This consistency check cannot establish the exactness
#' of approximate targets.
#'
#' Resolved stacks retain a named, per-frame `probability_quality` vector in
#' their `overlaps` attribute. Survey exports retain that vector in the
#' `samplyr_overlap_probability_quality` attribute, and printing a stack
#' identifies accepted approximate probabilities.
#'
#' @param frames A named list of registers, one per frame, with the same names
#'   as the components of the stack. Each is the population the corresponding
#'   design would draw from.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param by Named strings matching the stack's key to the columns holding
#'   it in the registers, in the same direction as a join:
#'   `by = c(person_id = "person_id")`, or one pair per column of a
#'   compound key, `by = c(region = "region", ea_id = "ea")`.
#' @param allow_approximate Logical, default `FALSE`. Allow approximate
#'   probability targets when resolving the component designs. See
#'   [exante_probabilities()] for the statistical limitations.
#'
#' @return An object of class `samplyr_exante_overlap_spec`, for
#'   `stack_frames()`'s `overlaps` argument.
#'
#' @examples
#' exante_overlaps(
#'   frames = list(
#'     area = data.frame(person_id = 1:10),
#'     list = data.frame(person_id = 5:14)
#'   ),
#'   by = c(person_id = "person_id")
#' )
#'
#' @seealso [exante_probabilities()] for one register,
#'   [declared_overlaps()] for naming columns that already hold them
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
        "i" = "Match the stack's key to the registers' column as a join
               does: {.code by = c(key_column = \"register_column\")}.",
        "i" = "It is never inferred: two tables sharing a column name is not
               evidence that the column means the same thing in both."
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
        "i" = "{.code frames = list(area = area_register, list =
               list_register)}."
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
      anyDuplicated(names(by)) > 0L
  ) {
    abort_samplyr(
      c(
        "{.arg by} must be named strings, one per column of the stack's
         key.",
        "i" = "Match the stack's key to the registers' columns as a join
               does: {.code by = c(key_column = \"register_column\")}, or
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
#' Every frame's register is resolved once, against the design of the
#' component that drew from it, and then read for every component. So a unit
#' selected from frame A gets its frame B chance from B's own design, which is
#' the quantity the expected estimator wants and the one a sample of A cannot
#' contain.
#' @noRd
resolve_exante_overlaps <- function(
  samples,
  spec,
  membership,
  call = caller_env()
) {
  frames <- names(samples)
  extra <- setdiff(names(spec$frames), frames)
  absent <- setdiff(frames, names(spec$frames))
  if (length(extra) > 0 || length(absent) > 0) {
    abort_samplyr(
      c(
        "{.fn exante_overlaps} must name every frame exactly once.",
        if (length(absent) > 0) c("x" = "No register for {.val {absent}}."),
        if (length(extra) > 0) c("x" = "No component named {.val {extra}}.")
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  key_col <- names(spec$by)
  register_col <- unname(spec$by)
  missing_key <- frames[
    !vapply(
      samples,
      function(component) {
        all(key_col %in% names(component))
      },
      logical(1)
    )
  ]
  if (length(missing_key) > 0) {
    abort_samplyr(
      c(
        "{.arg by} names a column the components do not have.",
        "x" = "{.field {key_col}} {?is/are} missing from {.val {missing_key}}."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }

  resolved <- lapply(frames, function(nm) {
    resolve_exante_probabilities(
      get_design(samples[[nm]]),
      spec$frames[[nm]],
      register_col,
      frame_label = paste0("the register for frame \"", nm, "\""),
      allow_approximate = spec$allow_approximate %||% FALSE,
      call = call
    )
  })
  names(resolved) <- frames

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
            "A unit of a frame is missing from that frame's register.",
            "x" = "{sum(unresolved)} unit{?s} of {.val {nm}}
                   {cli::qty(sum(unresolved))}belong{?s/} to {.val {q}} and
                   {cli::qty(sum(unresolved))}{?is/are} not in its register.",
            "i" = "The register must enumerate the frame, or the chance in
                   it cannot be resolved."
          ),
          class = "samplyr_error_stack_frames_overlaps",
          call = call
        )
      }
      ifelse(member[, q], resolved[[q]]$probability[position], 0)
    })
    column_matrix(values, nrow(component), frames)
  })
  names(matrices) <- frames

  # Check resolved own-frame chances against executed design weights.
  for (nm in frames) {
    check_exante_diagonal(samples[[nm]], matrices[[nm]][, nm], nm, call = call)
  }

  quality <- vapply(resolved, function(x) x$probability_quality, character(1))
  new_resolved_overlaps(matrices, probability_quality = quality)
}

#' The resolved form of an overlap declaration
#'
#' A class, so readers test what the object is rather than whether `cols` is
#' absent. `cols` stays `NULL` so nothing that reads it has to change.
#' @noRd
new_resolved_overlaps <- function(matrices, probability_quality = NULL) {
  structure(
    list(
      scale = "probabilities",
      cols = NULL,
      resolved = matrices,
      probability_quality = probability_quality
    ),
    class = "samplyr_resolved_overlaps"
  )
}

#' @noRd
is_resolved_overlaps <- function(x) {
  inherits(x, "samplyr_resolved_overlaps")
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
    abort_samplyr(
      c(
        "A resolved own-frame chance must be the selection that happened.",
        "x" = "{.val {frame}} disagrees with its own design weights on
               {gap$n} row{?s}.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} resolved against
               {.val {signif(gap$realized, 6)}} realized.",
        "i" = "The register given for a frame must be the population that
               frame's design drew from."
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}
