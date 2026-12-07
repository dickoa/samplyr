## Selection probabilities and expected hits resolved from a design

# Resolve cross-frame chances with execution's allocation machinery.
# Frame digests cannot serve because they may bin chances under internal keys.

#' Inclusion probabilities or expected hits without sampling
#'
#' @description
#' Returns, for each unit of a register, the expected number of times a
#' design selects it. The value is computed from the design and not observed
#' from a sample. It draws no random numbers, and it needs no execution.
#'
#' When no method of the design can select a unit more than once, that
#' number is the unit's selection probability, its first-order inclusion
#' probability. Under a method drawn with replacement or with minimum
#' replacement, it is the unit's expected number of hits, and it can exceed
#' one. The column `expectation_kind` says which of the two the result
#' holds.
#'
#' By default, every stage must supply exact values. Approximate targets
#' require `allow_approximate = TRUE` and are labeled in the result.
#'
#' The values check a design against its frame before fieldwork, give the
#' weights a sample will carry, and let [compare_designs()] compare two
#' designs unit by unit. A survey covering one population through several
#' registers needs them too, since the expected multiple-frame estimator
#' uses a unit's chance in the frames it was *not* selected from, which
#' [exante_overlaps()] resolves for a whole [stack_frames()] collection.
#'
#' @details
#' The value multiplies the chances of the stages. For a two-stage design it
#' is the chance the unit's cluster is selected times its chance within the
#' cluster. Expected hits multiply the same way, because each hit of a
#' cluster gets its own selection at the next stage. The value is therefore
#' the expected number of rows the unit has in a sample, and the values sum
#' to the expected number of rows, which is the sample size only when the
#' design fixes the number of rows. One cluster drawn from a cluster of one
#' unit and a cluster of four gives values that sum to 2.5, and a sample of
#' one row or of four.
#'
#' The stage-by-stage quantities come from the same allocation and chance
#' resolvers execution uses, so the weights of an executed sample reproduce
#' these numbers, and each row of a unit has `.weight` equal to one over the
#' unit's value. Agreement with weights verifies that the same targets were
#' used.
#' It does not establish that approximate targets are the method's actual
#' inclusion probabilities.
#'
#' A unit whose stage chances are all positive but whose product is too
#' small to store as a number is refused, instead of passing as a chance of
#' zero. [execute()] refuses the weight of such a unit in the same way.
#'
#' Panels and occasions are assigned by [execute()] and are not part of a
#' design, so the value is that of the whole selection. The weights of an
#' occasion also carry the activation of its panels, as [panel_assignment]
#' describes, so they need not equal one over this value.
#'
#' A phase-1 sample given as the register is the frame of the second phase,
#' so the value is the chance given that phase-1 sample. The weights of the
#' second phase carry phase 1 too, so they need not equal one over this
#' value.
#'
#' At a stage that sets `reserve` in [draw()], the value is the chance
#' of the whole list, the take plus its reserve, as `.weight_k` records it.
#' The take's share of it is `n / (n + reserve)` in a pool large enough for
#' the whole list.
#'
#' [frame_summary()] answers a different question. It reports the pools and
#' chances a design resolves, at whatever resolution the digest retained, and
#' returns no unit rows at all where that was a quantile summary.
#'
#' # Approximate probabilities
#'
#' `pps_sps` and `pps_pareto`, and custom methods declaring approximate
#' probabilities, are refused by default. With `allow_approximate = TRUE`,
#' their targets are returned and compounded across stages. The whole result
#' is labeled `"approximate"` if any stage has this probability contract,
#' including rows selected with certainty. Estimators using these targets
#' need not be design-unbiased. Methods declaring `"unknown"` probabilities
#' remain unsupported even with this opt-in.
#'
#' # What it refuses
#'
#' It refuses a method whose registered probabilities are `"unknown"`, and a
#' design given several registers, one per stage, because the compounding runs
#' along the rows of one register and the rows of two do not correspond. A stage
#' that sets `on_capped = "error"` in [draw()] and has a candidate pool smaller
#' than its take cannot be executed on the frame, so it is refused, as
#' [execute()] refuses it.
#'
#' @param design A `sampling_design` with a complete [draw()] on every stage.
#' @param frame The register, a data frame.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param key The column of `frame` identifying the population unit, bare
#'   or as `.data[[v]]`, or several with `c()` that together identify it,
#'   such as `c(region, ea_id)`. It must identify each row once, and no key
#'   column can be named `expectation`, `expectation_kind` or
#'   `expectation_quality`.
#' @param allow_approximate Logical, default `FALSE`. Explicitly accept
#'   approximate probability targets, with the limitations the section
#'   "Approximate probabilities" gives.
#'
#' @return A tibble with the key columns, `expectation`,
#'   `expectation_kind` and `expectation_quality` (`"exact"` or
#'   `"approximate"`), one row per unit in the register's own order.
#'   `expectation_kind` is `"expected_hits"` when a stage of the design can
#'   select a unit more than once, and `"inclusion_probability"` otherwise.
#'   It is the same on every row. Quality reflects the weakest stage's
#'   probability contract.
#'
#' @references
#' Lohr, S. L. (2021). Multiple-frame surveys for a multiple-data-source
#' world. *Survey Methodology*, 47(2), 229-263.
#'
#' @examples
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
#' # The design's own sample carries the same numbers, as 1 / .weight.
#' sample <- execute(design, register, seed = 1)
#' resolved <- exante_expectation(design, register, key = person_id)
#' all.equal(
#'   resolved$expectation[match(sample$person_id, resolved$person_id)],
#'   1 / sample$.weight
#' )
#'
#' # Four blocks drawn with replacement, then two persons in each hit of a
#' # block. A block can be hit more than once, so the values are expected
#' # hits, and those of the large block exceed one.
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
      "i" = "It identifies each unit of {.arg frame} in the result, one row
             per unit.",
      "i" = "Use a bare column of {.arg frame} with one value per row, or
             {.code c()} of columns that together name each row."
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
#' that join on the key do not have to take the column name apart again.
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
  # A product of positive chances that leaves the normal range of a double
  # would read as a chance of zero, or lose most of its digits.
  small <- which(expectation < .Machine$double.xmin & is.finite(log_sum))
  if (length(small) > 0L) {
    expectation[small] <- exp(log_sum[small])
    lost <- sum(expectation[small] < .Machine$double.xmin)
    if (lost > 0L) {
      abort_samplyr(
        c(
          "The expectations of {lost} unit{?s} cannot be stored as a number.",
          "x" = "Every stage gives the unit a positive chance, and their
                 product is below the smallest normal double.",
          "i" = "Check the measures of size and rates that give a unit a
                 chance this small."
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
        "{.fn exante_expectation} resolves one register.",
        "x" = "{supplied$n_supplied} were given, one per stage.",
        "i" = "The expectation is compounded along the rows of a register,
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
    draws = FALSE,
    call = call
  )
  check_reserve_order(design, schedule$stages, call = call)
  design <- resolve_cluster_nesting(design, schedule$entries)
  validate_certainty_bridge(design, schedule, call = call)
  # A sample reused as a frame numbers its rows for the new phase.
  for (i in seq_along(schedule$entries)) {
    schedule$entries[[i]]$frame <- with_phase_carried_columns(
      schedule$entries[[i]]$frame
    )
  }
  stage_frames <- effective_register_frames(
    schedule,
    design,
    prn_record = phase_prn_record(register, design, schedule$stages, call),
    call = call
  )
  frames_by_stage <- vector("list", length(design$stages))
  for (i in seq_along(schedule$entries)) {
    frames_by_stage[[schedule$entries[[i]]$stage]] <- stage_frames[[i]]
  }
  check_exante_stage_frames(design, frames_by_stage, call = call)
  # An empty register has no pools, so the strata a take names are not read.
  if (nrow(register) == 0L) {
    return(list(
      design = design,
      register = register,
      keys = keys,
      frames = frames_by_stage,
      stages = vector("list", length(design$stages))
    ))
  }
  # A design that refuses to execute on this frame has no expectations.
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
    resolved <- tryCatch(
      resolve_exante_pools(design, stage_idx, stage_frame, registry),
      error = function(e) {
        if (inherits(e, "samplyr_error")) {
          stop(e)
        }
        abort_samplyr(
          c(
            "Stage {stage_idx} cannot be resolved ex-ante.",
            "x" = "{conditionMessage(e)}"
          ),
          class = "samplyr_error_exante_unsupported",
          call = call
        )
      }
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
        "The design supplies approximate targets, not exact inclusion probabilities or expected hits.",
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
        "i" = "Expectations are resolved from the design, so every stage
               needs a {.fn draw}."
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
        "x" = "{.field {key_col}} repeat{?s/} {sum(repeated)} value{?s}.",
        "i" = "A register enumerates the population, so a repeated key is two
               rows for one unit and its expectation would be ambiguous."
      ),
      class = "samplyr_error_exante_key",
      call = call
    )
  }
  keys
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

#' Which rows of a register a stage takes with certainty
#'
#' By the rule the digest applies: an inclusion probability of one is
#' certainty, and an expected hit count of one is not, so a stage drawn with
#' replacement takes with certainty only the units its declared rule names.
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

#' Resolve overlap probabilities from the designs, instead of stating them
#'
#' @description
#' Builds the overlap specification [stack_frames()] takes as `overlaps`.
#' Instead of naming columns that already hold the chance each unit had in
#' every frame, it names the registers, and samplyr resolves the chances from
#' each component's own design with [exante_expectation()].
#'
#' This is the capability the expected multiple-frame estimator needs and that a
#' sample alone cannot supply: the probability a unit would have had in a
#' frame it was not selected from. Exact inclusion probabilities are required
#' by default. With `allow_approximate = TRUE`, approximate targets may be
#' used instead. The resulting estimator need not be design-unbiased.
#' A component's own resolved chance must equal the reciprocal of its
#' execution weight. This consistency check cannot establish the exactness
#' of approximate targets. A component that is an occasion of a rotating
#' sample fails this check when the activation of its panels changed its
#' weights. Its chances are then stated with [declared_overlaps()].
#'
#' A frame drawn with replacement or with minimum replacement is resolved
#' to expected hits, which can exceed one. The expected estimator divides
#' each selected row by the sum of the unit's values over the frames, and
#' that sum is the expected number of rows the unit has in the stack.
#'
#' A component that is a partial sample is resolved on the stages it
#' executed, the chance its weights hold. A unit listed in a register with
#' no chance there, such as a unit of size zero, takes zero in that frame.
#'
#' Resolved stacks retain two named, per-frame vectors in their `overlaps`
#' attribute, `expectation_quality` and `expectation_kind`. Survey exports
#' retain the first in the `samplyr_overlap_expectation_quality` attribute.
#' Printing a stack identifies accepted approximate probabilities and names
#' the frames resolved to expected hits.
#'
#' @param frames A named list of population registers, one per component of
#'   the stack, using the same names. Every unit listed in a register must
#'   be marked as a member of that frame, even if its chance there is zero.
#'   Supply the original frame in its original row order for full
#'   verification against the recorded fingerprint. A register with
#'   reordered rows or extra columns can pass the available checks and
#'   still raise `samplyr_warning_register_unverified`, because the digest
#'   cannot confirm which chance belongs to each key. The same warning is
#'   raised when no usable digest is available. The survey exports then
#'   refuse `estimator = "expected"` on the stack
#'   (`samplyr_error_register_unverified`), since that estimator reads the
#'   chance of every unit, selected or not. A register whose chances read
#'   no design column is not affected. If the checks detect a
#'   mismatch in row count, required design columns, pool sizes or
#'   selection chances, the register is refused.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param by Named strings matching the stack's key to the columns holding
#'   it in the registers, in the same direction as a join:
#'   `by = c(person_id = "person_id")`, or one pair per column of a
#'   compound key, `by = c(region = "region", ea_id = "ea")`.
#' @param allow_approximate Logical, default `FALSE`. Allow approximate
#'   probability targets when resolving the component designs. See
#'   [exante_expectation()] for the statistical limitations.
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
#' @seealso [exante_expectation()] for one register,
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
  if (anyNA(names(frames)) || anyDuplicated(names(frames)) > 0L) {
    named <- names(frames)[!is.na(names(frames))]
    abort_samplyr(
      c(
        "{.arg frames} must name each register once.",
        "x" = if (anyNA(names(frames))) {
          "A register has a missing name."
        } else {
          "{.val {unique(named[duplicated(named)])}} {?names/name} more
           than one register."
        },
        "i" = "Each name is the frame whose design the register is resolved
               against, so two registers of one name leave it unknown which
               one the frame drew from."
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
        "{.arg by} must be named strings, one per column of the stack's
         key, each mapped to a register column of its own.",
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
  key,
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

  if (!setequal(names(spec$by), key) || length(spec$by) != length(key)) {
    abort_samplyr(
      c(
        "{.arg by} must map the columns of the stack's key.",
        "x" = "The key is {.field {key}}, and {.arg by} maps
               {.field {names(spec$by)}}.",
        "i" = "The key identifies a unit of the population in every frame,
               so the registers are joined on it:
               {.code by = c({key[[1]]} = \"register_column\")}."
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
      listed <- !member[, q] & !is.na(position)
      if (any(listed)) {
        abort_samplyr(
          c(
            "A unit listed in a frame's register must belong to that frame.",
            "x" = "{sum(listed)} unit{?s} of {.val {nm}}
                   {cli::qty(sum(listed))}{?is/are} in the register of
                   {.val {q}} and not flagged in {.field {membership[[q]]}}.",
            "i" = "The register must enumerate the frame, so a unit it lists
                   is a member, even with a chance of zero there."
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

  # Check resolved own-frame chances against executed design weights.
  for (nm in frames) {
    check_exante_diagonal(samples[[nm]], matrices[[nm]][, nm], nm, call = call)
    check_overlap_totals(matrices[[nm]], nm, call = call)
  }
  # Said once every check a register can fail has passed.
  if (any(unverified)) {
    cli_warn(
      c(
        "The register{?s} of {.val {frames[unverified]}} could not be checked
         unit by unit against the frame its sample was drawn from.",
        "x" = "{cli::qty(sum(unverified))}{?It differs/They differ} from the
               recorded frame in columns
               or row order, while pools and chances match. The frame digest
               records no key, so it cannot tell a reordered or extended
               register from one whose keys or design values moved between
               units the sample did not select.",
        "i" = "The expected estimator reads each unit's own chance, so the
               survey exports refuse it on this stack. Pass the frame
               {.fn execute} used to have it checked."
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
#' stage and the unit faced a random selection there: a positive chance and
#' no certainty, read by `exante_stage_certainty()`. A certainty or a unit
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

#' Refuse a register that is not the frame its component was drawn from
#'
#' A register supplies the chances of the units its component did not
#' select, which the component's weights cannot check. The component's frame
#' digest is the reference: its design columns, row count and role
#' fingerprint, then, when the fingerprint differs, its pools and chances.
#' The frame execute() used, by its exact fingerprint, is checked whole. Any
#' other register whose pools and chances match is returned as unverified,
#' since pools and chances compared as sets cannot tie a key to its chance.
#' @return `"exact"` for the frame execute() used, `"unverified"` when the
#'   register could not be checked unit by unit, `"chances"` when its chances
#'   read no column, and `"unchecked"` without a usable digest. Only an exact
#'   register vouches for the values of columns the chances do not read,
#'   such as a PRN.
#' @noRd
check_register_record <- function(component, register, frame, call) {
  digest <- get_frame_digest(component)
  usable <- is.data.frame(register) &&
    !is_null(digest) &&
    !identical(digest$status, "invalidated") &&
    length(digest$frames) == 1L
  if (!usable) {
    cli_warn(
      c(
        "The register of {.val {frame}} could not be checked against the
         frame its sample was drawn from.",
        "i" = "Only a sample executed on one frame with a frame digest
               records it. The chances are those of the register as
               supplied."
      ),
      class = "samplyr_warning_register_unverified",
      call = call
    )
    return("unchecked")
  }
  design <- executed_design(component)
  stages <- get_stages_executed(component)
  record <- digest$frames[[1]]
  # The frame execute() used, every column and row: keys tied to chances.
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
        "The register of {.val {frame}} is not the frame its sample was
         drawn from.",
        "x" = problem,
        "i" = "The expected estimator reads the chance of every unit of the
               register, selected or not, so a design value changed on an
               unselected unit changes it too. Pass the frame
               {.fn execute} used."
      ),
      class = "samplyr_error_register_mismatch",
      call = call
    )
  }
  # Pools and chances read as sets cannot tie a key to its chance. A frame
  # whose chances read no column has nothing to tie.
  if (is_null(record$fingerprint_roles)) "chances" else "unverified"
}

#' How many units of the registers no frame can select
#'
#' A unit listed in some register whose chances sum to zero over every
#' frame can never be sampled, so it lies outside the population the
#' expected estimator estimates.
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
#' A partial sample's weights hold the chance of the stages it ran, so its
#' chances in the registers are resolved on those stages alone.
#' @noRd
executed_design <- function(sample) {
  design <- get_design(sample)
  design$stages <- design$stages[seq_len(max(get_stages_executed(sample)))]
  design
}

#' Refuse a register whose key cannot be matched to the stack's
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
          "{.field {register_col[[i]]}} cannot match the register of
           {.val {q}} to the stack's key.",
          "x" = "The register holds
                 {.cls {vctrs::vec_ptype_full(register_value)}} and the
                 stack's {.field {key_col[[i]]}} holds
                 {.cls {vctrs::vec_ptype_full(stack_value)}}.",
          "i" = "Give the key the same type in both."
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
    metadata <- attr(component, "metadata")
    # An occasion's weights carry its activation, which no register holds.
    cause <- if (is_null(metadata$occasion)) {
      c(
        "i" = "The register given for a frame must be the population that
               frame's design drew from."
      )
    } else {
      occasion <- sample_occasion_phrase(metadata)
      c(
        "i" = "{.val {frame}} realizes {occasion}. Its weights carry the
               activation of its panels, and the registers resolve the
               chance of the whole master.",
        "i" = "State the chances of the occasion with
               {.fn declared_overlaps}, or stack the master."
      )
    }
    abort_samplyr(
      c(
        "A resolved own-frame chance must be the selection that happened.",
        "x" = "{.val {frame}} disagrees with its own design weights on
               {gap$n} row{?s}.",
        "i" = "Worst: {.val {signif(gap$supplied, 6)}} resolved against
               {.val {signif(gap$realized, 6)}} realized.",
        cause
      ),
      class = "samplyr_error_stack_frames_overlaps",
      call = call
    )
  }
  invisible(NULL)
}
