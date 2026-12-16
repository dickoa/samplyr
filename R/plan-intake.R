#' Is this the schedule class samplyr consumes directly?
#' @noRd
is_svyplan_schedule <- function(x) {
  inherits(x, "svyplan_schedule")
}

#' Check that a planning schedule contains the fields samplyr reads
#'
#' The schedule has no format version. The class and the fields read
#' are checked instead, and the meaning of each field is pinned by
#' `test-svyplan-contract.R`.
#' @noRd
check_svyplan_schedule <- function(x, arg = "schedule", call = caller_env()) {
  if (!is_svyplan_schedule(x)) {
    abort_samplyr(
      "{.arg {arg}} must be an {.cls svyplan_schedule}.",
      class = "samplyr_error_svyplan_schedule",
      call = call
    )
  }
  reads <- list(
    schedule = c(
      "period",
      "subround",
      "selection",
      "cohort",
      "panel",
      "active",
      "visit"
    ),
    tail_commitments = c(
      "period",
      "subround",
      "selection",
      "cohort",
      "panel",
      "visit"
    ),
    selections = c(
      "selection",
      "entry_period",
      "panels",
      "panel_issue",
      "integer_issue"
    )
  )
  for (table in names(reads)) {
    columns <- if (is.data.frame(x[[table]])) names(x[[table]])
    missing <- setdiff(reads[[table]], columns)
    if (length(missing) > 0L) {
      abort_svyplan_schedule_field(
        arg,
        paste0("$", table),
        missing,
        call = call
      )
    }
  }
  missing <- setdiff(
    c("subrounds", "horizon", "retain_psus", "panel_parameters"),
    names(x)
  )
  if (length(missing) == 0L) {
    missing <- setdiff(
      c("k", "r_min", "block_width"),
      names(x$panel_parameters)
    )
    if (length(missing) > 0L) {
      abort_svyplan_schedule_field(
        arg,
        "$panel_parameters",
        missing,
        call = call
      )
    }
  } else {
    abort_svyplan_schedule_field(arg, "the schedule", missing, call = call)
  }
  invisible(x)
}

#' @noRd
abort_svyplan_schedule_field <- function(
  arg,
  where,
  missing,
  call = caller_env()
) {
  abort_samplyr(
    c(
      "{.arg {arg}} lacks fields samplyr reads from an
       {.cls svyplan_schedule}.",
      "x" = "{.field {where}} has no {.field {missing}}.",
      "i" = "Rebuild the schedule with {.fn svyplan::design_schedule}."
    ),
    class = "samplyr_error_svyplan_schedule",
    call = call
  )
}

#' Fieldwork occasions of an svyplan schedule
#'
#' An svyplan schedule indexes time by reporting `period` and `subround`,
#' and its own `wave` column is the place of an interview in the rotation
#' pattern. samplyr draws once per subround, so its occasion is that subround's
#' place in the fieldwork sequence.
#' @noRd
svyplan_draw_occasions <- function(plan, tab) {
  as.integer((tab$period - 1L) * plan$subrounds + tab$subround)
}

#' Coerce svyplan objects for draw()
#'
#' Uses svyplan's `as.data.frame()` contract for tabular plans and the
#' design context for multi-stage ones. A stage is "stage-aware" when it
#' is clustered or is not the first stage. There, cluster plans pass the
#' value for that stage (PSU count, then per-cluster sample size) instead
#' of a grand total.
#'
#' - `n_alloc()` and `n_alloc_joint()` results (class `svyplan_alloc`):
#'   named per-stratum vector. A plan with `$stages` of 2 or more fields
#'   PSUs and sample sizes within them: stage 1 gets `.n_1` and stage k
#'   gets `.take_<k>` of the integer solution, solved or fixed, all named by
#'   stratum. An element allocation (`$stages` of 1) gives `.n` at the stage
#'   it sizes, at any stage index. A stage stratified by several variables
#'   gets a data frame keyed on them instead, when the plan's table contains
#'   them all and they identify its rows. Otherwise the vector is returned
#'   and `draw()` rejects it.
#' - Certainty-aware allocations (an `n_alloc_joint()` fit with a `psu`
#'   register): never coerced. `draw()` intercepts them before this
#'   function runs: a clustered, stratified stage 1 fields the plan's
#'   stored classification (`certainty_bridge_spec()`) and stage 2 applies
#'   its per-PSU sample sizes (`certainty_take_spec()`). Any plan passed to
#'   this function is in a context the bridge does not support and stops
#'   with an error, because the element-total fallback would misstate the
#'   design.
#' - `n_multi()` results with domains: data frame keyed on the domain
#'   columns (requires a matching `stratify_by()`).
#' - `n_cluster()` results: `as.integer()` returns the integerized
#'   field design as a stage vector named by stage (`names(n$n)`).
#'   A stage-aware context reads the value of its stage, and a flat
#'   single-stage design the product (integer element total). For
#'   per-domain plans, each domain's integer stage sizes are read from
#'   `$integer$domains`, which svyplan rounds within the domain's
#'   budget, matched on the domain columns. A plan without them has only
#'   continuous sizes, which are rounded up.
#' - Other svyplan objects: scalar total via `as.integer()`.
#' @noRd
coerce_svyplan_n <- function(
  n,
  stage_index = 1L,
  clustered = FALSE,
  strata_vars = NULL
) {
  rlang::local_error_call(caller_env())
  here <- current_env()
  stage_aware <- clustered || stage_index > 1L

  if (is_svyplan_alloc(n)) {
    detail <- as.data.frame(n, solution = "integer")
    keyed <- length(strata_vars) > 1L &&
      is_null(svyplan_strata_key_problem(detail, strata_vars))
    per_stratum <- function(field) {
      values <- svyplan_counts(detail[[field]], field, call = here)
      if (!keyed) {
        return(stats::setNames(values, detail$stratum))
      }
      out <- detail[strata_vars]
      out$n <- values
      out
    }
    if (is_certainty_alloc_plan(n)) {
      deeper <- if (stage_index > 2L) {
        c(
          "x" = "At stage {stage_index}, the sample sizes per PSU of the plan
                 cannot be applied. They apply directly below the PSUs, or
                 below stages that select one unit in each PSU, such as one
                 segment per EA, and a stage between them here does not
                 select exactly one unit per PSU.",
          "i" = "To apply them at this stage, divide the sample size of each
                 PSU by the number k of its units selected at the stage
                 above, stratify this stage by the PSU identifier and pass
                 the results as a table:
                 {.code stratify_by(psu_id) |> draw(n = data.frame(psu_id =
                 plan$psu$psu_id, n = plan$psu$.take_2 / k))}."
        )
      }
      abort_samplyr(
        c(
          "A certainty-aware svyplan allocation cannot be converted to the
           sample sizes of a stage.",
          "x" = "The plan selects every certainty PSU with certainty, with a
                 separate sample size within it, and selects the remaining
                 PSUs by PPS. Stratum totals computed from it would give a
                 different design.",
          deeper %||%
            c(
              "i" = "Pass it to {.fn draw} at a clustered, stratified stage 1
                     with a PPS method of exact inclusion probabilities, and
                     {.fn execute} applies the classification of the plan."
            )
        ),
        class = "samplyr_error_svyplan_certainty_plan"
      )
    }
    stages <- svyplan_alloc_stages(n)
    if (stages == 1L) {
      sizes <- per_stratum(".n")
      # A stratum enumerated in the plan remains a take-all stratum on a later
      # register.
      whole <- detail[["take_all"]] %in% TRUE
      if (!any(whole)) {
        return(sizes)
      }
      if (is.data.frame(sizes)) {
        sizes$n[whole] <- Inf
      } else {
        sizes[whole] <- Inf
      }
      return(sizes)
    }
    if (stage_index == 1L && !clustered) {
      abort_samplyr(
        c(
          "This svyplan allocation plans PSUs, then elements within them.",
          "i" = "Declare the cluster structure with {.fn cluster_by} at stage 1 (on an EA-level frame, cluster by the EA id)."
        ),
        class = "samplyr_error_svyplan_clustered_plan"
      )
    }
    if (stage_index > stages) {
      abort_samplyr(
        c(
          "This svyplan allocation covers {stages} stages. The design is at stage {stage_index}.",
          "i" = "Pass an explicit {.arg n} for stages beyond the plan."
        ),
        class = "samplyr_error_svyplan_stage"
      )
    }
    if (stage_index == 1L) {
      return(per_stratum(".n_1"))
    }
    return(per_stratum(paste0(".take_", stage_index)))
  }

  if (
    inherits(n, "svyplan_n") &&
      identical(n$type, "multi") &&
      !is_null(n$domains)
  ) {
    tab <- as.data.frame(n, solution = "integer")
    out <- tab[,
      setdiff(names(tab), grep("^\\.", names(tab), value = TRUE)),
      drop = FALSE
    ]
    out$n <- as.integer(ceiling(tab$.n))
    return(out)
  }

  if (inherits(n, "svyplan_cluster")) {
    stage_cols <- names(n$n)
    if (!is_null(n$domains)) {
      dom <- as.data.frame(n, solution = "continuous")
      keep <- setdiff(
        names(dom),
        c(stage_cols, grep("^\\.", names(dom), value = TRUE))
      )
      if (!stage_aware) {
        abort_samplyr(
          c(
            "This svyplan plan allocates per domain and per stage.",
            # Set the cli plural quantity from `keep`.
            "i" = "Use it in a design with {.fn stratify_by} on the domain variable{?s} {.val {keep}} and {.fn cluster_by} at stage 1."
          ),
          class = "samplyr_error_svyplan_domains"
        )
      }
      if (stage_index > n$stages) {
        abort_samplyr(
          "This svyplan plan covers {n$stages} stages. The design is at stage {stage_index}.",
          class = "samplyr_error_svyplan_stage"
        )
      }
      out <- dom[, keep, drop = FALSE]
      stage_col <- stage_cols[stage_index]
      whole <- n$integer$domains
      # Rounding each stage up can exceed the budget the plan was sized to.
      if (is_null(whole)) {
        out$n <- as.integer(ceiling(dom[[stage_col]]))
        return(out)
      }
      at <- if (all(c(keep, stage_col) %in% names(whole))) {
        vctrs::vec_match(out[keep], whole[keep])
      }
      if (is_null(at) || anyNA(at)) {
        abort_samplyr(
          c(
            "This svyplan plan's whole domain sizes do not match its domains.",
            "x" = if (is_null(at)) {
              "{.code $integer$domains} lacks {.val {setdiff(c(keep, stage_col), names(whole))}}."
            } else {
              "{.code $integer$domains} has no row for {sum(is.na(at))} domain{?s} of {.code $domains}."
            },
            "i" = "The plan object is inconsistent. Rebuild it with {.fn svyplan::n_cluster}."
          ),
          class = "samplyr_error_svyplan_domains"
        )
      }
      out$n <- svyplan_counts(whole[[stage_col]][at], stage_col)
      return(out)
    }
    stages <- as.integer(n)
    if (stage_aware) {
      if (stage_index > length(stages)) {
        abort_samplyr(
          "This svyplan plan covers {length(stages)} stages. The design is at stage {stage_index}.",
          class = "samplyr_error_svyplan_stage"
        )
      }
      return(stages[[stage_index]])
    }
    return(as.integer(prod(stages)))
  }

  if (inherits(n, c("svyplan_n", "svyplan_power"))) {
    return(as.integer(n))
  }
  n
}

#' What to pass instead of an svyplan panel plan
#'
#' A panel plan sizes an entire panel, and a rotating one a schedule of
#' selections, so `draw()` rejects it and identifies the count to use
#' instead.
#' A rotating plan's startup depends on its start and rotation, which only
#' the schedule resolves, so the hint points to the schedule's count of
#' each selection. `NULL` for anything else, a `prec_panel()` assessment
#' included, which sizes nothing.
#' @noRd
panel_size_hint <- function(n) {
  if (!inherits(n, "svyplan_panel") || is_null(n$solved)) {
    return(NULL)
  }
  if (!is_null(n$n_cohorts)) {
    return(paste(
      "A rotating panel plan is issued selection by selection. Build its",
      "schedule with {.fn svyplan::design_schedule} and pass the",
      "{.field integer_issue} of each selection in",
      "{.code schedule$selections} as {.arg n}, for the startup and for each",
      "later selection. Without a schedule, {.code ceiling(plan$n_entrants)}",
      "is the number of elements of one selection."
    ))
  }
  "A panel plan contains the number of units to issue in {.field n_issued}.
   Pass {.code ceiling(plan$n_issued)}."
}

#' Is this an svyplan object draw() takes as a size?
#'
#' `n_alloc()` and `n_alloc_joint()` return `svyplan_alloc`, which does not
#' inherit from `svyplan_n`.
#' @noRd
is_svyplan_size <- function(x) {
  inherits(
    x,
    c("svyplan_n", "svyplan_power", "svyplan_cluster", "svyplan_alloc")
  )
}

#' Is this a classic or joint svyplan allocation?
#' @noRd
is_svyplan_alloc <- function(x) {
  inherits(x, "svyplan_alloc")
}

#' Stop with an error for svyplan objects that are not sample sizes
#'
#' A precision assessment (`svyplan_prec`, from `prec_alloc()`,
#' `prec_alloc_joint()` or another `prec_*()`) reports the precision of
#' sizes it was given. An allocation saved by svyplan before 0.26.0 is a
#' `svyplan_n` of type "alloc", whose fields changed names, and the scalar
#' fallback would turn it into one grand total.
#' @noRd
check_svyplan_size <- function(n, call = caller_env()) {
  if (inherits(n, "svyplan_prec")) {
    abort_samplyr(
      c(
        "{.arg n} is an svyplan precision assessment, not a sample size.",
        "i" = "Pass the sizing result it assessed, or turn the assessment
               back into one with the matching sizing function, for example
               {.code svyplan::n_alloc_joint(assessment)}.",
        "i" = "Or pass the stage counts as {.arg n} directly."
      ),
      class = "samplyr_error_svyplan_assessment",
      call = call
    )
  }
  if (inherits(n, "svyplan_n") && identical(n$type, "alloc")) {
    abort_samplyr(
      c(
        "{.arg n} is an allocation from svyplan before 0.26.0.",
        "i" = "Rebuild it with {.fn svyplan::n_alloc} or
               {.fn svyplan::n_alloc_joint}, or pass the stage counts as
               {.arg n} directly."
      ),
      class = "samplyr_error_svyplan_legacy_plan",
      call = call
    )
  }
  invisible(NULL)
}

#' The number of stages an allocation fields
#'
#' svyplan records it on every allocation: 1 for an element allocation, 2
#' or more for a plan of PSUs and takes, and 2 for a PSU register fit.
#' @noRd
svyplan_alloc_stages <- function(plan, call = caller_env()) {
  stages <- plan$stages
  if (
    !is.numeric(stages) ||
      length(stages) != 1L ||
      is.na(stages) ||
      stages < 1 ||
      stages != floor(stages)
  ) {
    abort_samplyr(
      c(
        "This svyplan allocation does not record how many stages it fields.",
        "i" = "Rebuild it with {.fn svyplan::n_alloc} or
               {.fn svyplan::n_alloc_joint}, which record {.code $stages}."
      ),
      class = "samplyr_error_svyplan_field",
      call = call
    )
  }
  as.integer(stages)
}

#' Whole counts from a plan field, or a classed error
#'
#' svyplan reports field sizes as numbers. A missing field, a value that is
#' not a whole non-negative count, or one beyond R's integer range would
#' otherwise reach `draw()` as NULL or NA.
#' @noRd
svyplan_counts <- function(values, field, call = caller_env()) {
  if (is_null(values)) {
    abort_samplyr(
      c(
        "This svyplan plan has no {.field {field}} for this stage.",
        "i" = "Rebuild the plan with the svyplan function that made it, or
               pass the stage counts as {.arg n} directly."
      ),
      class = "samplyr_error_svyplan_field",
      call = call
    )
  }
  values <- unname(values)
  if (!is.numeric(values)) {
    bad <- rep(TRUE, length(values))
  } else {
    bad <- !is.finite(values) | values < 0 | values != floor(values)
  }
  if (any(bad)) {
    abort_samplyr(
      c(
        "This svyplan plan's {.field {field}} contains {sum(bad)} value{?s}
         that {?is/are} not a whole count.",
        "i" = "Pass the stage counts as {.arg n} directly."
      ),
      class = "samplyr_error_svyplan_field",
      call = call
    )
  }
  limit <- .Machine$integer.max
  if (any(values > limit)) {
    largest <- format(max(values), big.mark = ",", scientific = FALSE)
    abort_samplyr(
      c(
        "This svyplan plan's {.field {field}} exceeds the largest count
         samplyr supports ({limit}).",
        "x" = "The largest value is {largest}."
      ),
      class = "samplyr_error_svyplan_field",
      call = call
    )
  }
  as.integer(values)
}

#' Warn when a plan's sample size can already cover the losses a reserve
#' covers
#'
#' The only place where samplyr reads a plan's rates. The note is issued when a
#' rate below 1 can have affected the sample size. A sample size at a stage
#' above the last depends on that stage's response rate, and a sample size of
#' final-stage units on `eligibility_rate` and `resp_rate`. The rates are the
#' ones the fit used, as svyplan reports them, so samplyr never restates
#' svyplan's precedence between arguments, frame columns and measure columns.
#'
#' For `n_multi()` the rows that can affect the sample size are exactly
#' those that set it, because the sample size is the ceiling of the largest
#' requirement and a row below the maximum cannot change it. For the other
#' plans every row used is read, because a target with slack can still move
#' the allocation or a stage bound. A rate of 1 in one place then cannot hide
#' a lower one elsewhere, and the lowest below 1 is reported with the place
#' where it applies.
#' @noRd
warn_reserve_plan_rates <- function(
  plan,
  reserve,
  stage_index,
  clustered = FALSE,
  call = caller_env()
) {
  if (is_null(reserve)) {
    return(invisible(NULL))
  }
  stage_aware <- clustered || stage_index > 1L
  certainty <- is_certainty_alloc_plan(plan)
  plan_stages <- if (certainty) {
    2L
  } else if (
    stage_aware && (inherits(plan, "svyplan_cluster") || is_svyplan_alloc(plan))
  ) {
    as.integer(plan$stages %||% 1L)
  } else {
    1L
  }
  # A register's sample size can apply below stages that keep one unit of
  # each PSU.
  plan_stage <- if (certainty) min(stage_index, 2L) else stage_index
  final <- plan_stage >= plan_stages
  names <- if (final) {
    c("eligibility_rate", "resp_rate")
  } else {
    paste0("resp_rate_", plan_stage)
  }
  lowest <- lapply(names, function(name) {
    rates <- plan_rate_values(plan, name, plan_stage, stage_aware)
    rates <- rates[!is.na(rates$value) & rates$value < 1, , drop = FALSE]
    if (nrow(rates) == 0L) {
      return(NULL)
    }
    first <- which.min(rates$value)
    list(
      name = name,
      label = rates$label[first],
      value = rates$value[first],
      where = rates$where[first],
      count = nrow(rates)
    )
  })
  lowest <- Filter(Negate(is_null), lowest)
  if (length(lowest) == 0L) {
    return(invisible(NULL))
  }
  shown <- vapply(
    lowest,
    function(rate) {
      where <- if (!is.na(rate$where)) {
        paste0(" ", gsub("([{}])", "\\1\\1", rate$where))
      } else {
        ""
      }
      lowest_of <- if (rate$count > 1L) ", its lowest value below 1" else ""
      paste0(
        "{.code ",
        rate$label,
        " = ",
        format(rate$value),
        "}",
        where,
        lowest_of
      )
    },
    character(1)
  )
  below <- vapply(lowest, function(rate) rate$name, character(1))
  covers <- c(
    if ("eligibility_rate" %in% below) "replace ineligible units",
    if (any(below != "eligibility_rate")) "cover nonresponse at this stage"
  )
  warn_samplyr(
    c(
      paste(
        "The plan given as {.arg n} computes the sample size with",
        if (length(below) == 1L) "a rate" else "rates",
        "below 1 for losses that the {.arg reserve} also covers."
      ),
      "x" = paste0(
        "The plan sets ",
        paste(shown, collapse = " and "),
        ". The reserve units also ",
        paste(covers, collapse = " and "),
        ", so fieldwork in a pool can continue until it has more
         responding units than the plan requires."
      ),
      "i" = paste(
        "Set",
        if (length(below) == 1L) "this rate" else "these rates",
        "to 1 in the plan and use the reserve to replace the lost units."
      ),
      "i" = if (final && "resp_rate" %in% below) {
        paste(
          "Keep {.code resp_rate} if it accounts for nonresponse within
           responding units.",
          if ("eligibility_rate" %in% below) {
            "Set {.code eligibility_rate} to 1 in either case."
          }
        )
      }
    ),
    class = "samplyr_warning_reserve_plan_rates",
    call = call
  )
  invisible(NULL)
}

#' Every value a plan used for one rate, with where it applies
#'
#' Returns a data frame with the rate's `value`, the `label` to print it
#' under and `where` it applies (NA for a plan-wide value).
#'
#' - `n_alloc()` and `n_alloc_joint()` fits: `$rates`, one row per stratum,
#'   or per stratum and indicator for a joint fit, with `resp_rate_<k>`,
#'   `resp_rate` and `eligibility_rate` after svyplan's precedence.
#' - `n_cluster()` fits: one rate per stage, from the indicator table when
#'   the fit has one (each row filled from the stage defaults) and from
#'   `params$resp_rate` otherwise. Eligibility is plan-wide.
#' - `n_multi()` fits: the indicator table, filled from the arguments, read
#'   only on the rows whose requirement in `$detail` equals the size the
#'   plan or its domain fields. A domain raised to `min_n_domain` has no
#'   such row. svyplan omits an `eligibility_rate` column of ones.
#' - Other plans: the value in `params`.
#' @noRd
plan_rate_values <- function(plan, name, stage, stage_aware) {
  rows <- function(value, label = name, where = NA_character_) {
    value <- suppressWarnings(as.numeric(value))
    data.frame(
      value = value,
      label = rep_len(label, length(value)),
      where = rep_len(where, length(value)),
      stringsAsFactors = FALSE
    )
  }
  params <- plan$params
  if (inherits(plan, "svyplan_cluster")) {
    if (identical(name, "eligibility_rate")) {
      return(rows(params$eligibility_rate))
    }
    stages <- as.integer(plan$stages %||% length(params$resp_rate))
    labels <- c(paste0("resp_rate_", seq_len(stages - 1L)), "resp_rate")
    # A flat total is inflated by every stage's rate.
    at <- if (stage_aware) min(stage, stages) else seq_len(stages)
    tab <- plan$indicators
    if (is.data.frame(tab) && all(labels[at] %in% names(tab))) {
      # svyplan labels an unnamed indicator by its row, as in `$detail`.
      where <- paste(
        "for indicator",
        if (is_null(tab$name)) seq_len(nrow(tab)) else tab$name
      )
      for (col in intersect(params$domain_cols, names(tab))) {
        where <- paste0(where, " in ", col, " ", tab[[col]])
      }
      return(do.call(
        rbind,
        lapply(labels[at], function(col) {
          rows(tab[[col]], label = col, where = where)
        })
      ))
    }
    rates <- as.numeric(params$resp_rate %||% rep(1, stages))
    return(rows(rates[at], label = labels[at]))
  }
  if (inherits(plan, "svyplan_multi")) {
    return(multi_rate_values(plan, name, rows))
  }
  if (!is_svyplan_alloc(plan)) {
    return(rows(params[[name]]))
  }
  tab <- plan$rates
  if (!is.data.frame(tab) || is_null(tab[[name]])) {
    return(rows(numeric(0)))
  }
  where <- paste("in stratum", tab$stratum)
  if (!is_null(tab$name)) {
    where <- paste0(where, " for indicator ", tab$name)
  }
  rows(tab[[name]], where = where)
}

#' The rates of an `n_multi()` fit on the indicator rows that set its sample
#' size
#'
#' An unnamed indicator is labeled by its row in `$indicators`, as svyplan
#' labels it in `$detail`. When the two tables cannot be matched, every row
#' is read.
#' @noRd
multi_rate_values <- function(plan, name, rows) {
  tab <- plan$indicators
  if (!is.data.frame(tab) || is_null(tab[[name]])) {
    return(rows(numeric(0)))
  }
  domain_cols <- intersect(plan$params$domain_cols, names(tab))
  key <- tab[domain_cols]
  key$name <- if (is_null(tab$name)) seq_len(nrow(tab)) else tab$name
  where <- paste("for indicator", key$name)
  for (col in domain_cols) {
    where <- paste0(where, " in ", col, " ", tab[[col]])
  }
  detail <- plan$detail
  at <- NULL
  if (is.data.frame(detail) && all(c(names(key), ".n") %in% names(detail))) {
    size <- if (length(domain_cols) > 0L) {
      dom <- plan$domains
      dom$.n[vctrs::vec_match(detail[domain_cols], dom[domain_cols])]
    } else {
      rep_len(as.numeric(plan$n), nrow(detail))
    }
    sets <- which(abs(detail$.n - size) <= sqrt(.Machine$double.eps) * size)
    at <- tryCatch(
      vctrs::vec_match(detail[sets, names(key), drop = FALSE], key),
      error = function(e) NULL
    )
  }
  if (is_null(at) || anyNA(at)) {
    at <- seq_len(nrow(tab))
  }
  rows(tab[[name]][at], where = where[at])
}

#' Why an allocation table cannot key a stage's strata, or NULL
#'
#' The table must contain every stratification variable, and together they
#' must distinguish its rows.
#' @noRd
svyplan_strata_key_problem <- function(detail, strata_vars) {
  missing <- setdiff(strata_vars, names(detail))
  if (length(missing) > 0L) {
    return(list(missing = missing))
  }
  if (anyDuplicated(detail[strata_vars]) > 0L) {
    return(list(duplicated = TRUE))
  }
  NULL
}

#' Detect a certainty-aware svyplan allocation
#'
#' An `n_alloc_joint()` fit with a `psu` register. The register in
#' `$params$psu` is svyplan's documented stable mark. The column fallback
#' covers a fit whose params were stripped in transit, and both directions
#' were verified against svyplan's `.psu_result()`.
#' @noRd
is_certainty_alloc_plan <- function(n) {
  is_svyplan_alloc(n) &&
    (!is_null(n$params$psu) || ".n_psu_certain" %in% names(n$detail))
}
