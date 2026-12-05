#' Design effect and effective sample size
#'
#' These are the \pkg{svyplan} generics re-exported by samplyr. Samplyr adds
#' `tbl_sample` methods rather than defining competing generics.
#'
#' The `tbl_sample` methods report the **weighting loss**: how much precision
#' the realized weights cost relative to a self-weighting sample of the same
#' size. This is Kish's design effect,
#' \eqn{n \sum w_i^2 / (\sum w_i)^2}{n * sum(w^2) / sum(w)^2}, computed from
#' the `.weight` column, so it equals 1 for a self-weighting design and rises
#' with weight variability. It is outcome-independent, which is what makes it
#' available from the sample alone.
#'
#' It is one component of a full design effect and not a substitute for one.
#' Clustering and stratification also move precision, and neither is visible in
#' the weights. To estimate a design effect that reflects them, fit the design
#' and ask the estimator: `as_svydesign()` then `survey::svymean(deff = TRUE)`,
#' which is outcome-specific by necessity. To *anticipate* the clustering
#' component before collecting data, name the planning arguments in the same
#' call: `design_effect(x, icc = , take = )` forwards them to
#' [svyplan::design_effect()] and returns the weighting loss multiplied by the
#' anticipated clustering component. Positional arguments are refused, since
#' these methods take no outcome variable. A sample whose reserve is not settled
#' is refused, since its weights describe the whole list.
#'
#' @param x A `tbl_sample`, or a numeric weight vector passed to the svyplan
#'   method.
#' @param ... Passed to the svyplan method: the planning arguments `icc`,
#'   `take` and `var_ratio` are the useful ones here. For a design of more
#'   than two stages, `icc` and `take` hold one value per stage below the
#'   first. Every argument must be named. svyplan reports any name it does
#'   not recognize.
#'
#' @return `design_effect()` returns a numeric `svyplan_deff` object. Use
#'   [as.double()] for the value. `effective_n()` returns a numeric scalar.
#'
#' @examples
#' set.seed(1207)
#' frame <- data.frame(
#'   id = 1:200,
#'   stratum = rep(c("A", "B"), each = 100),
#'   income = c(rnorm(100, 50, 10), rnorm(100, 80, 15))
#' )
#'
#' # A disproportionate allocation costs precision through its weights
#' samp <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = c(A = 10, B = 40)) |>
#'   execute(frame, seed = 1213)
#'
#' design_effect(samp)
#' effective_n(samp)
#'
#' # A proportional allocation is self-weighting, so the loss is 1
#' prop_samp <- sampling_design() |>
#'   stratify_by(stratum) |>
#'   draw(n = c(A = 25, B = 25)) |>
#'   execute(frame, seed = 1213)
#'
#' design_effect(prop_samp)
#'
#' # Anticipating the clustering component: the weighting loss above,
#' # multiplied by the clustering component the planning arguments imply
#' design_effect(samp, icc = 0.05, take = 25)
#'
#' @references
#' Kish, L. (1965). *Survey Sampling*. Wiley.
#'
#' @seealso [svyplan::design_effect()], [svyplan::effective_n()],
#'   [svyplan::varcomp()], [svyplan::n_cluster()],
#'   [as_svydesign()] to hand the design to \pkg{survey} for an
#'   outcome-specific design effect
#'
#' @family diagnostics
#' @name design_effect
#' @importFrom svyplan design_effect effective_n
#' @export
svyplan::design_effect

#' @rdname design_effect
#' @export
svyplan::effective_n

#' @rdname design_effect
#' @export
design_effect.tbl_sample <- function(x, ...) {
  check_weighting_deff_dots(enquos(...), "design_effect")
  design_effect(weights = sample_weights(x, "design_effect"), ...)
}

#' @rdname design_effect
#' @export
effective_n.tbl_sample <- function(x, ...) {
  check_weighting_deff_dots(enquos(...), "effective_n")
  effective_n(weights = sample_weights(x, "effective_n"), ...)
}

#' Refuse a positional argument to the weighting-loss verbs
#'
#' `design_effect(x, y)` is the natural first thing to try, and it reads as
#' "the design effect for `y`". These methods take no outcome: the weighting
#' loss is computed from `.weight` alone, which is what makes it available
#' without one. Unguarded, the outcome is forwarded to svyplan and forced
#' there, so the user is told `object 'y' not found`.
#'
#' Only positional values are refused. Named arguments legitimately forward
#' to svyplan's planning components, and svyplan rejects the names it does
#' not know, so re-checking them here would duplicate a check that already
#' exists and would have to track svyplan's releases.
#'
#' @param dots The caller's `...`, captured with `enquos()`. The names are
#'   read without forcing the values.
#' @noRd
check_weighting_deff_dots <- function(dots, fn, call = rlang::caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))
  unnamed <- sum(!nzchar(nms))
  if (unnamed == 0L) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "{.fn {fn}} takes no outcome variable.",
      "x" = "{unnamed} argument{?s} {?was/were} passed positionally.",
      "i" = "It reports the weighting (Kish) design effect, computed from
             the {.field .weight} column alone.",
      "i" = "For an outcome-specific design effect, export the sample with
             {.fn as_svydesign} and use
             {.code survey::svymean(deff = TRUE)}.",
      "i" = "To add an anticipated clustering component, name the planning
             arguments: {.code {fn}(x, icc = , take = )}."
    ),
    class = "samplyr_error_unnamed_argument",
    call = call
  )
}

#' Extract the weight column a weighting-loss calculation needs
#' @noRd
sample_weights <- function(x, fn) {
  check_single_replicate(x, fn)
  check_sample_unmodified(x, fn)
  check_reserve_settled(x, fn, action = "measure the weighting loss of")
  w <- x[[".weight"]]
  if (is.null(w)) {
    abort_samplyr(
      "tbl_sample has no {.field .weight} column.",
      class = "samplyr_error_tbl_sample_missing_attributes"
    )
  }
  w
}

#' Is this the schedule class samplyr consumes directly?
#' @noRd
is_svyplan_schedule <- function(x) {
  inherits(x, "svyplan_schedule")
}

#' Check that a planning schedule holds what samplyr reads
#'
#' The schedule carries no format version. The class and the fields read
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
      "operational_issue"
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
#' is clustered or is not the first stage. There, cluster plans hand over
#' the value for that stage (PSU count, then per-cluster take) instead
#' of a grand total.
#'
#' - `n_alloc()` and `n_alloc_joint()` results (class `svyplan_alloc`):
#'   named per-stratum vector. A plan with `$stages` of 2 or more fields
#'   PSUs and takes within them: stage 1 gets `n_1_int` and stage k gets
#'   `take_<k>_int`, solved or fixed, all named by stratum. An element
#'   allocation
#'   (`$stages` of 1) gives `n_int` at whatever stage it sizes. A stage
#'   stratified by several variables gets a data frame keyed on them
#'   instead, when the plan's table carries them all and they identify its
#'   rows. Otherwise the vector is returned and `draw()` refuses it.
#' - Certainty-aware allocations (an `n_alloc_joint()` fit with a `psu`
#'   register): never coerced. `draw()` intercepts them before this
#'   function runs: a clustered, stratified stage 1 fields the plan's
#'   stored classification (`certainty_bridge_spec()`) and stage 2 applies
#'   its per-PSU takes (`certainty_take_spec()`). Any plan reaching this
#'   function is in a context the bridge does not serve and is refused,
#'   because the element-total fallback would misstate the design.
#' - `n_multi()` results with domains: data frame keyed on the domain
#'   columns (requires a matching `stratify_by()`).
#' - `n_cluster()` results: `as.integer()` returns the integerized
#'   field design as a stage vector named by stage (`names(n$n)`).
#'   Stage-aware contexts take the value for their stage, a flat
#'   single-stage design takes the product (operational element total).
#'   Per-domain plans take each domain's whole stage sizes from
#'   `$operational$domains`, which svyplan rounds within the domain's
#'   budget, matched on the domain columns. A plan without them gives only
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
  stage_aware <- clustered || stage_index > 1L

  if (is_svyplan_alloc(n)) {
    detail <- as.data.frame(n)
    keyed <- length(strata_vars) > 1L &&
      is_null(svyplan_strata_key_problem(detail, strata_vars))
    per_stratum <- function(field) {
      values <- svyplan_counts(detail[[field]], field)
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
          "x" = "At stage {stage_index}, the plan's per-PSU takes have no
                 stage to attach to. They apply directly below the PSUs, or
                 below stages that keep one unit of each PSU, such as one
                 segment per EA, and a stage in between here takes more.",
          "i" = "To field them here, split each PSU's take over the k units
                 the stage above keeps in it, stratify this stage by the PSU
                 id and pass the split takes as a table:
                 {.code stratify_by(psu_id) |> draw(n = data.frame(psu_id =
                 plan$psu$psu_id, n = plan$psu$take_2 / k))}."
        )
      }
      abort_samplyr(
        c(
          "This svyplan allocation is certainty-aware and cannot be a stage size.",
          "x" = "The plan takes every certainty PSU whole, at its own take, and draws the remaining PSUs by PPS; coercing it to per-stratum totals would field a different design.",
          deeper %||%
            c(
              "i" = "Pass it to {.fn draw} at a clustered, stratified stage 1 with an exact-pik PPS method, and samplyr fields the plan's own classification."
            )
        ),
        class = "samplyr_error_svyplan_certainty_plan"
      )
    }
    stages <- svyplan_alloc_stages(n)
    if (stages == 1L) {
      return(per_stratum("n_int"))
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
      return(per_stratum("n_1_int"))
    }
    return(per_stratum(paste0("take_", stage_index, "_int")))
  }

  if (
    inherits(n, "svyplan_n") &&
      identical(n$type, "multi") &&
      !is_null(n$domains)
  ) {
    tab <- as.data.frame(n)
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
      dom <- as.data.frame(n)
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
      whole <- n$operational$domains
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
              "{.code $operational$domains} lacks {.val {setdiff(c(keep, stage_col), names(whole))}}."
            } else {
              "{.code $operational$domains} has no row for {sum(is.na(at))} domain{?s} of {.code $domains}."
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
#' A panel plan sizes a whole panel, and a rotating one a schedule of
#' selections, so `draw()` refuses it and names the count to take instead.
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
      "schedule with {.fn svyplan::design_schedule} and pass each",
      "selection's {.field operational_issue} from",
      "{.code schedule$selections} as {.arg n}, the startup and each later",
      "intake its own. Without a schedule,",
      "{.code ceiling(plan$n_entrants)} is one intake of elements."
    ))
  }
  "A panel plan sizes the units issued. Pass {.code ceiling(plan$n_issued)}."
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

#' Refuse svyplan objects that are not sample sizes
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

#' Whole counts from a plan field, or a typed refusal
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
        "This svyplan plan's {.field {field}} holds {sum(bad)} value{?s} that
         {?is/are} not a whole count.",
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

#' Warn when a plan's take can already cover the losses a reserve covers
#'
#' The one place samplyr reads a plan's rates. The note appears when a rate
#' below 1 can have affected the take. A take at a stage above the last
#' depends on that stage's response rate, and a take of final-stage units on
#' `eligibility_rate` and `resp_rate`. The rates are the ones the fit used,
#' as svyplan reports them, so samplyr never restates svyplan's precedence
#' between arguments, frame columns and measure columns.
#'
#' For `n_multi()` the rows that can affect the take are exactly those that
#' set its size, because the take is the ceiling of the largest requirement
#' and a row below the maximum cannot change it. For the other plans every
#' row used is read, since a target with slack can still move the
#' allocation or a stage bound. A rate of 1 in one place then cannot hide a
#' lower one elsewhere, and the lowest below 1 is named with where it
#' applies.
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
  # A register's take can sit below stages that keep one unit of each PSU.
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
    if ("eligibility_rate" %in% below) "replaces ineligible units",
    if (any(below != "eligibility_rate")) "covers nonresponse at this stage"
  )
  cli::cli_warn(
    c(
      paste(
        "The plan behind {.arg n} sized the take with",
        if (length(below) == 1L) "a rate" else "rates",
        "below 1 for losses that the {.arg reserve} also covers."
      ),
      "x" = paste0(
        "It sets ",
        paste(shown, collapse = " and "),
        ". The reserve also ",
        paste(covers, collapse = " and "),
        ", so each pool can be worked
         until it holds more responding units than the plan needed."
      ),
      "i" = paste(
        "Plan the take with",
        if (length(below) == 1L) "this rate" else "these rates",
        "at 1 and let the reserve replace the units lost."
      ),
      "i" = if (final && "resp_rate" %in% below) {
        paste(
          "Keep {.code resp_rate} if it covers nonresponse within responding
           units.",
          if ("eligibility_rate" %in% below) {
            "The advice still holds for {.code eligibility_rate}."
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
#'   such row. svyplan leaves out an `eligibility_rate` column of ones.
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

#' The rates of an `n_multi()` fit on the indicator rows that set its take
#'
#' An unnamed indicator is labelled by its row in `$indicators`, as svyplan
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
#' The table must hold every stratification variable, and together they must
#' tell its rows apart.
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
    (!is_null(n$params$psu) || "n_psu_certain" %in% names(n$detail))
}

#' Methods that field a certainty plan's remainder exactly
#'
#' The plan promises exactly `n_psu_draw` PSUs at the plan's own inclusion
#' probabilities. Random-size methods break the count and order-sampling
#' methods only approximate the probabilities, so both are out.
#' @noRd
certainty_bridge_methods <- c(
  "pps_systematic",
  "pps_brewer",
  "pps_cps",
  "pps_sampford"
)

#' Build the bridge spec a certainty plan hands to draw()
#'
#' Extracts plain data only, never the svyplan object: the register with its
#' classification and takes, the per-stratum remainder draw, and provenance.
#' Everything the plan owns is refused as a draw() argument, and the
#' plan-level disagreement check runs here so a design that cannot be fielded
#' fails at build time as well as at the execute gate.
#' @noRd
certainty_bridge_spec <- function(
  plan,
  strata_vars,
  cluster_vars,
  method,
  certainty_size,
  certainty_prop,
  min_n,
  max_n,
  has_alloc,
  call = rlang::caller_env()
) {
  refuse <- function(...) {
    abort_samplyr(
      c(...),
      class = "samplyr_error_svyplan_certainty_plan",
      call = call
    )
  }

  if (is_null(strata_vars)) {
    refuse(
      "A certainty plan needs the stage stratified by the plan's stratum variable.",
      "i" = "Use {.fn stratify_by} with the single variable whose values match the register's {.code stratum}."
    )
  }
  if (length(strata_vars) > 1L) {
    refuse(
      "A certainty plan names its strata in one column, and this stage is stratified by {.val {strata_vars}}.",
      "i" = "Stratify by the one column the plan was built on, for example a combined {.code paste(region, urban_rural)}, whose values match the register's {.code stratum}."
    )
  }
  if (length(cluster_vars) != 1L) {
    refuse(
      "A certainty plan needs a single cluster variable at stage 1.",
      "i" = "Use {.fn cluster_by} with the variable whose values match the register's {.code psu_id}."
    )
  }
  if (!method %in% certainty_bridge_methods) {
    refuse(
      "A certainty plan requires an exact-pik fixed-size PPS method.",
      "x" = "Method {.val {method}} cannot field exactly {.code n_psu_draw} PSUs at the plan's probabilities.",
      "i" = "Use one of {.val {certainty_bridge_methods}}."
    )
  }
  if (!is_null(certainty_size) || !is_null(certainty_prop)) {
    refuse(
      "{.arg certainty_size} and {.arg certainty_prop} cannot accompany a certainty plan.",
      "i" = "The plan already owns the classification; samplyr fields it as stored."
    )
  }
  if (!is_null(min_n) || !is_null(max_n)) {
    refuse(
      "{.arg min_n} and {.arg max_n} cannot accompany a certainty plan.",
      "i" = "The plan's allocation is already settled; bounds would alter it silently."
    )
  }
  if (has_alloc) {
    refuse(
      "A certainty plan cannot be combined with {.code stratify_by(alloc = )}.",
      "i" = "The plan already allocates; use plain {.fn stratify_by}."
    )
  }

  register <- normalize_certainty_register(plan, refuse)

  detail <- plan$detail
  needed <- c("stratum", "n_psu_certain", "n_psu_draw")
  if (!all(needed %in% names(detail))) {
    refuse("The plan's {.code $detail} lacks the certainty split columns.")
  }

  strata <- as.character(detail$stratum)
  n_psu_certain <- stats::setNames(as.numeric(detail$n_psu_certain), strata)
  n_psu_draw <- stats::setNames(as.numeric(detail$n_psu_draw), strata)

  held <- vapply(
    strata,
    function(h) sum(register$certainty[register$stratum == h]),
    numeric(1)
  )
  if (!isTRUE(all.equal(unname(held), unname(n_psu_certain)))) {
    refuse(
      "The plan's register and its {.code $detail} disagree on the certainty split.",
      "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
    )
  }

  zone_m <- plan$params$n_psu_per_zone
  if (is_null(zone_m) != is_null(register$zone)) {
    refuse(
      "The plan's zones and its {.code n_psu_per_zone} disagree: one is recorded without the other.",
      "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
    )
  }
  if (!is_null(zone_m)) {
    if (!is.numeric(zone_m) || length(zone_m) != 1L || !zone_m %in% c(1, 2)) {
      refuse(
        "A zoned certainty plan must draw one or two PSUs per zone.",
        "x" = "The plan records {.code n_psu_per_zone = {zone_m}}."
      )
    }
    zone_m <- as.integer(zone_m)
    if (
      "n_zone" %in%
        names(detail) &&
        !isTRUE(all.equal(
          as.numeric(detail$n_zone) * zone_m,
          unname(n_psu_draw)
        ))
    ) {
      refuse(
        "The plan's {.code $detail} disagrees with itself: {.code n_psu_draw} is not {zone_m} PSU{?s} per zone.",
        "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
      )
    }
  }
  problem <- certainty_zoning_problem(register, n_psu_draw, zone_m)
  if (!is_null(problem)) {
    refuse(
      "The plan's zones break the zoned design.",
      "x" = "{problem}",
      "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
    )
  }

  check_certainty_plan_disagreement(
    register,
    n_psu_draw,
    method = method,
    zone_m = zone_m,
    call = call
  )

  take_2 <- certainty_nominal_take(plan, strata)

  spec <- list(
    role = "select",
    register = register,
    n_psu_draw = n_psu_draw,
    take_2 = stats::setNames(take_2, strata),
    strata_var = strata_vars,
    id_var = cluster_vars,
    svyplan_version = as.character(utils::packageVersion("svyplan"))
  )
  if (!is_null(zone_m)) {
    spec$n_psu_per_zone <- zone_m
  }
  list(spec = spec, n_total = n_psu_certain + n_psu_draw)
}

#' The nominal take below the PSUs a certainty plan was fitted with
#'
#' Provenance only: the take fielded in each PSU is the register's
#' `take_2`, which differs from the nominal take for a certainty PSU. The
#' nominal take is `$detail$take_2_int` per stratum, for a solved or a
#' fixed take. NA when the plan records none.
#' @noRd
certainty_nominal_take <- function(plan, strata) {
  detail <- plan$detail
  if (is_null(detail$take_2_int)) {
    return(rep(NA_real_, length(strata)))
  }
  as.numeric(detail$take_2_int[match(strata, as.character(detail$stratum))])
}

#' The first way a register breaks its zones or variance groups, or NULL
#'
#' The one contract `draw()` and the execute gate both apply. `m` is NULL
#' for an unzoned plan.
#' @noRd
certainty_zoning_problem <- function(register, n_psu_draw, m) {
  if (!is_null(m)) {
    problem <- certainty_zone_problem(register, n_psu_draw, m)
    if (!is_null(problem)) {
      return(problem)
    }
  }
  certainty_pair_problem(register, m)
}

#' The first way a register breaks the variance groups, or NULL
#'
#' A plan drawing one PSU per zone fixes, before selection, the groups of
#' zones its variance is collapsed in. `variance_group` is constant within a
#' zone, numbered from 1, and each group holds two or three zones. A plan with a
#' single zone in total has one group of one zone. Other plans carry no
#' groups.
#' @noRd
certainty_pair_problem <- function(register, m) {
  group <- register$variance_group
  if (is_null(group)) {
    if (identical(m, 1L)) {
      return("The plan draws one PSU per zone but records no variance groups.")
    }
    return(NULL)
  }
  if (!identical(m, 1L)) {
    return(cli::format_inline(
      "The plan records variance groups, which only a plan drawing one PSU per zone has."
    ))
  }
  zone <- register$zone
  if (!identical(is.na(group), is.na(zone))) {
    bad <- register$psu_id[is.na(group) != is.na(zone)]
    return(cli::format_inline(
      "PSU {.val {shown_values(bad)}} {cli::qty(length(bad))}{?has/have} a zone without a variance group, or a group without a zone."
    ))
  }
  zoned <- !is.na(zone)
  cells <- unique(data.frame(
    stratum = register$stratum[zoned],
    zone = zone[zoned],
    variance_group = group[zoned],
    stringsAsFactors = FALSE
  ))
  split_zone <- duplicated(cells[c("stratum", "zone")])
  if (any(split_zone)) {
    at <- which(split_zone)[1]
    return(cli::format_inline(
      "Zone {.val {cells$zone[at]}} of stratum {.val {cells$stratum[at]}} is split across variance groups."
    ))
  }
  groups <- sort(unique(cells$variance_group))
  if (!identical(as.numeric(groups), as.numeric(seq_along(groups)))) {
    return(cli::format_inline(
      "The variance groups must be numbered from 1 without gaps, but they are {.val {groups}}."
    ))
  }
  if (nrow(cells) == 1L) {
    return(NULL)
  }
  size <- tabulate(cells$variance_group, length(groups))
  bad <- which(size < 2L | size > 3L)
  if (length(bad) > 0) {
    return(cli::format_inline(
      "Variance group {.val {bad[1]}} holds {size[bad[1]]} zone{?s}, but each group needs two or three."
    ))
  }
  NULL
}

#' The first way a register breaks the zoned design, or NULL
#'
#' A stratum that draws cuts its remainder into `n_psu_draw / m` zones,
#' numbered from 1, each holding more than `m` PSUs, since a zone of `m` or
#' fewer is a census and its PSUs are certainty. Certainty PSUs and the
#' remainder of a stratum that draws nothing have no zone. Read from the
#' register alone, so `draw()` and the execute gate apply the same contract.
#' @noRd
certainty_zone_problem <- function(register, n_psu_draw, m) {
  zone <- register$zone
  stray <- !is.na(zone) & register$certainty
  if (any(stray)) {
    return(cli::format_inline(
      "Certainty PSU {.val {shown_values(register$psu_id[stray])}} {cli::qty(sum(stray))}{?has/have} a zone."
    ))
  }
  for (h in names(n_psu_draw)) {
    draw_h <- n_psu_draw[[h]]
    rest <- register$stratum == h & !register$certainty
    z <- zone[rest]
    if (draw_h <= 0) {
      if (any(!is.na(z))) {
        return(cli::format_inline(
          "Stratum {.val {h}} draws no PSU but has zones."
        ))
      }
      next
    }
    if (anyNA(z)) {
      return(cli::format_inline(
        "Stratum {.val {h}} draws PSUs, but {sum(is.na(z))} of its noncertainty PSU{?s} {?has/have} no zone."
      ))
    }
    n_zone <- draw_h %/% m
    if (draw_h != n_zone * m || !setequal(z, seq_len(n_zone))) {
      return(cli::format_inline(
        "Stratum {.val {h}} draws {.val {draw_h}} PSUs, which needs zones 1 to {.val {draw_h / m}}, but its zones are {.val {sort(unique(z))}}."
      ))
    }
    small <- which(tabulate(z, n_zone) <= m)
    if (length(small) > 0) {
      return(cli::format_inline(
        "In stratum {.val {h}}, {length(small)} zone{?s} ({.val {small}}) {cli::qty(length(small))}hold{?s/} {.val {m}} or fewer PSUs, which is a census, not a draw."
      ))
    }
  }
  NULL
}

#' The register a bridge stage stores, in one normalized shape
#'
#' Both bridge stages extract it the same way so a stage-2 plan can be
#' compared with stage 1's by identity.
#' @noRd
normalize_certainty_register <- function(plan, refuse) {
  register <- plan$psu
  if (is_null(register$psu_id)) {
    refuse(
      "This certainty plan has no {.code psu_id}, so its PSUs cannot be matched to a frame.",
      "i" = "Rebuild the plan with a {.code psu_id} column in the register: {.code svyplan::n_alloc_joint(..., psu = )}."
    )
  }
  if (is_null(register$take_2)) {
    refuse(
      "This certainty plan does not carry the per-PSU takes ({.code take_2}).",
      "i" = "Rebuild it with {.code svyplan::n_alloc_joint(..., psu = )}, which records the operational takes on {.code $psu}."
    )
  }
  if (anyDuplicated(register$psu_id)) {
    refuse("The plan's register has duplicated {.code psu_id} values.")
  }
  out <- data.frame(
    psu_id = register$psu_id,
    stratum = as.character(register$stratum),
    N = as.numeric(register$N),
    certainty = as.logical(register$certainty),
    take_2 = as.numeric(register$take_2),
    stringsAsFactors = FALSE
  )
  if (!is_null(register$.zone)) {
    zone <- register$.zone
    if (!is.numeric(zone) || any(!is.na(zone) & zone != floor(zone))) {
      refuse("The plan's register has zones that are not whole numbers.")
    }
    out$zone <- as.integer(zone)
  }
  if (!is_null(register$.variance_group)) {
    group <- register$.variance_group
    if (
      !is.numeric(group) ||
        any(!is.na(group) & (group < 1 | group != floor(group)))
    ) {
      refuse(
        "The plan's register has variance groups that are not positive whole numbers."
      )
    }
    out$variance_group <- as.integer(group)
  }
  out
}

#' Whether two stored registers are the same plan's
#'
#' A design file reads whole numbers back as integers and factors as their
#' labels, so `psu_id` is compared by value, an integer equal to a double
#' and a factor equal to its labels, never a number equal to a label. A
#' 64-bit integer id is compared in its own type. Every other column, and
#' the row order, must be identical.
#' @noRd
same_certainty_register <- function(a, b) {
  if (
    !is.data.frame(a) ||
      !is.data.frame(b) ||
      !identical(names(a), names(b)) ||
      nrow(a) != nrow(b)
  ) {
    return(FALSE)
  }
  id_value <- function(x) {
    if (is.factor(x)) {
      return(as.character(x))
    }
    if (is.numeric(x)) as.numeric(x) else x
  }
  ids_a <- a$psu_id
  ids_b <- b$psu_id
  if (inherits(ids_a, "integer64") || inherits(ids_b, "integer64")) {
    if (!is.numeric(ids_a) || !is.numeric(ids_b)) {
      return(FALSE)
    }
    pair <- wide_integer_ids(ids_a, ids_b)
    # A 64-bit integer is stored in a double's bits, two of which read as
    # NaN, so the comparison is of the bits.
    # Missing positions are compared one by one, so an id the conversion
    # cannot hold never meets a missing id of the other register.
    if (
      !identical(as.vector(is.na(pair$x)), as.vector(is.na(ids_a))) ||
        !identical(as.vector(is.na(pair$table)), as.vector(is.na(ids_b))) ||
        !identical(
          unclass(pair$x),
          unclass(pair$table),
          num.eq = FALSE,
          single.NA = FALSE
        )
    ) {
      return(FALSE)
    }
  } else if (!identical(id_value(ids_a), id_value(ids_b))) {
    return(FALSE)
  }
  rest <- setdiff(names(a), "psu_id")
  identical(as.list(a[rest]), as.list(b[rest]))
}

#' Build the take spec a certainty plan hands to its take stage's draw()
#'
#' The take stage applies the plan's per-PSU takes inside the PSUs a bridged
#' stage 1 selected, at stage 2 or below stages that keep one unit of each
#' PSU, so it requires that stage and the same plan. Within-PSU
#' stratification is allowed only with an `alloc` method: samplyr's scalar
#' size at a stratified stage means n per stratum, so a bare stratification
#' would silently draw the take in every cell, while `alloc` is the
#' grammar's own way of splitting a stage total.
#' @noRd
certainty_take_spec <- function(
  plan,
  design,
  method,
  mos,
  frac,
  certainty_size,
  certainty_prop,
  min_n,
  max_n,
  has_alloc,
  strata_vars,
  clustered,
  stage,
  call = rlang::caller_env()
) {
  refuse <- function(...) {
    abort_samplyr(
      c(...),
      class = "samplyr_error_svyplan_certainty_plan",
      call = call
    )
  }

  stage1 <- design$stages[[1]]$draw_spec$certainty_plan
  if (is_null(stage1) || !identical(stage1$role, "select")) {
    refuse(
      "A certainty plan's take stage needs the same plan at a bridged stage 1.",
      "i" = "Pass {.code n = plan} at a clustered, stratified stage 1 first; the per-PSU takes assume that selection."
    )
  }
  register <- normalize_certainty_register(plan, refuse)
  if (!same_certainty_register(register, stage1$register)) {
    refuse(
      "The plan at stage {stage} is not the plan stage 1 was built from.",
      "i" = "Pass the same fitted plan at both stages."
    )
  }
  if (clustered) {
    refuse(
      "A certainty plan's take stage selects elements, not clusters.",
      "i" = "Remove {.fn cluster_by} at this stage. The plan's takes are
             elements of each PSU."
    )
  }
  if (!method %in% c("srswor", "systematic")) {
    refuse(
      "A certainty plan's take is an equal-probability element selection.",
      "x" = "Method {.val {method}} is not; use {.val srswor} or {.val systematic}."
    )
  }
  if (!is_null(mos)) {
    refuse("{.arg mos} cannot accompany a certainty plan's take stage.")
  }
  if (!is_null(frac)) {
    refuse(
      "{.arg frac} cannot accompany a certainty plan.",
      "i" = "The plan supplies each PSU's take."
    )
  }
  if (!is_null(certainty_size) || !is_null(certainty_prop)) {
    refuse(
      "{.arg certainty_size} and {.arg certainty_prop} cannot accompany a certainty plan."
    )
  }
  if (!is_null(min_n) || !is_null(max_n)) {
    refuse(
      "{.arg min_n} and {.arg max_n} cannot accompany a certainty plan.",
      "i" = "The plan's takes are already settled; bounds would alter them silently."
    )
  }
  if (!is_null(strata_vars) && !has_alloc) {
    refuse(
      "Stratifying a certainty plan's take stage needs an {.arg alloc} method.",
      "x" = "A scalar size at a stratified stage means that size per stratum, so a bare stratification would draw each PSU's take in every cell.",
      "i" = "State the split with {.code stratify_by(..., alloc = )}; the per-PSU take is the total it distributes."
    )
  }

  spec <- stage1
  spec$role <- "take"
  spec
}

#' Do the stages between the PSUs and a stage keep one unit of each PSU?
#'
#' A certainty plan's per-PSU take then is the take inside the one unit each
#' selected PSU keeps, such as a segment of a large EA. A stratified stage
#' takes one unit per stratum, so more than one per parent.
#' @param from,to The stages in between, none when `to < from`.
#' @noRd
takes_one_per_parent <- function(design, from, to) {
  if (to < from) {
    return(TRUE)
  }
  all(vapply(
    design$stages[from:to],
    function(stage) {
      n <- stage$draw_spec$n
      !is_null(stage$clusters) &&
        is_null(stage$strata) &&
        is_null(stage$draw_spec$frac) &&
        is.numeric(n) &&
        length(n) == 1L &&
        isTRUE(n == 1)
    },
    logical(1)
  ))
}

#' Refuse a plan whose executable selection rule caps a noncertainty PSU
#'
#' The plan fixes its certainty PSUs, and the fielded remainder caps by
#' `n_psu_draw * N_i / sum(N_rest)`, or in a zoned plan by
#' `m * N_i / N_zone` within each zone. svyplan plans a remainder no PSU
#' of which reaches probability one, but a plan edited or built elsewhere
#' can push the largest noncertainty PSU there. Fielding it would silently
#' alter the plan, so the refusal runs before any RNG is consumed, from
#' the register alone.
#' @noRd
check_certainty_plan_disagreement <- function(
  register,
  n_psu_draw,
  method,
  zone_m = NULL,
  call = NULL
) {
  for (h in names(n_psu_draw)) {
    draw_h <- n_psu_draw[[h]]
    if (draw_h <= 0) {
      next
    }
    rest <- register$stratum == h & !register$certainty
    if (!any(rest)) {
      next
    }
    pik <- certainty_remainder_chance(
      register$N[rest],
      draw_h,
      if (is_null(zone_m)) NULL else register$zone[rest],
      zone_m
    )
    capped <- is_certainty_probability(pik)
    if (any(capped)) {
      ids <- register$psu_id[rest][capped]
      where <- if (is_null(zone_m)) {
        cli::format_inline(
          "In stratum {.val {h}}, drawing {draw_h} of the noncertainty PSUs"
        )
      } else {
        cli::format_inline(
          "In stratum {.val {h}}, drawing {zone_m} PSU{?s} per zone"
        )
      }
      abort_samplyr(
        c(
          "The plan's classification and the executable selection rule disagree.",
          "x" = "{where} by {.val {method}} gives PSU {.val {shown_values(ids, Inf)}} an inclusion probability of at least one, but the plan holds {cli::qty(length(ids))}{?it/them} noncertainty.",
          "i" = "Flag the PSU in the register's {.code certainty} column and refit the plan with {.code svyplan::n_alloc_joint()}."
        ),
        class = "samplyr_error_certainty_plan_disagreement",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Positions of PSU ids in a register's ids, matched by value
#'
#' Numbers match numbers, an integer and a double alike, and labels match
#' labels, a factor and its levels alike. Base R would compare a number
#' with a label as text, which writes 100000 as "1e+05", so whether the ids
#' matched depended on their size. Ids that are numbers on one side and
#' labels on the other are refused. A 64-bit integer id (`bit64`) is matched
#' in its own type, never narrowed to a double, which would merge
#' neighboring ids above 2^53.
#' @noRd
register_id_positions <- function(
  ids,
  register_ids,
  id_var,
  call = caller_env()
) {
  if (is.numeric(ids) != is.numeric(register_ids)) {
    abort_samplyr(
      c(
        "The PSU ids of the frame and of the certainty plan's register are
         of different types.",
        "x" = "{.field {id_var}} is {.cls {class(ids)[1]}} in the frame and
               {.cls {class(register_ids)[1]}} in the register.",
        "i" = "Convert one of them, so that both hold numbers or both hold
               labels."
      ),
      class = "samplyr_error_certainty_register_mismatch",
      call = call
    )
  }
  at <- if (!is.numeric(ids)) {
    match(as.character(ids), as.character(register_ids))
  } else if (
    !inherits(ids, "integer64") &&
      !inherits(register_ids, "integer64")
  ) {
    match(as.numeric(ids), as.numeric(register_ids))
  } else {
    pair <- wide_integer_ids(ids, register_ids)
    vctrs::vec_match(pair$x, pair$table, na_equal = FALSE)
  }
  # A missing id names no PSU, and neither does one its class declares
  # missing, such as a code of haven's labelled_spss, whose stored value
  # the conversions above keep.
  at[is.na(ids)] <- NA_integer_
  at[at %in% which(is.na(register_ids))] <- NA_integer_
  at
}

#' Two numeric id vectors, one of them 64-bit, in the 64-bit type
#'
#' A double becomes a 64-bit integer only where it is a whole number inside
#' the type's range, so no fraction is truncated and no id is narrowed to a
#' double. Any other position is missing, which matches nothing, and the
#' vector keeps its length so positions do not shift. A classed number, such
#' as haven's labelled or units, is read by its stored value, as the other
#' numeric types are.
#' @noRd
wide_integer_ids <- function(x, table) {
  to <- if (inherits(table, "integer64")) table[0] else x[0]
  widen <- function(v) {
    if (inherits(v, "integer64")) {
      return(vctrs::vec_cast(v, to))
    }
    v <- vctrs::vec_data(v)
    if (is.integer(v)) {
      return(vctrs::vec_cast(v, to))
    }
    ok <- is.finite(v) & v == trunc(v) & v > -2^63 & v < 2^63
    out <- vctrs::vec_init(to, length(v))
    out[ok] <- vctrs::vec_cast(v[ok], to)
    out
  }
  list(x = widen(x), table = widen(table))
}

#' A bridge pool's forced certainty rows and each row's zone
#'
#' Selection, the digest and joint quantities all read a stratum pool's
#' certainty plan through this, so they agree on which rows are certain and
#' which zone each of the others is drawn in. `zone` is NULL for an unzoned
#' plan.
#' @noRd
certainty_pool_rows <- function(draw_spec, data) {
  if (is_null(draw_spec$certainty_ids)) {
    return(list(forced_idx = NULL, zone = NULL))
  }
  id_var <- draw_spec$certainty_plan$id_var
  ids <- data[[id_var]]
  zones <- draw_spec$certainty_zones
  forced <- register_id_positions(ids, draw_spec$certainty_ids, id_var)
  list(
    forced_idx = which(!is.na(forced)),
    zone = if (!is_null(zones)) {
      zones$zone[register_id_positions(ids, zones$psu_id, id_var)]
    }
  )
}

#' Does this stage draw a certainty plan's zones one PSU at a time?
#'
#' Only the selecting stage. The take stage carries the same plan.
#' @noRd
draws_one_per_zone <- function(draw_spec) {
  plan <- draw_spec$certainty_plan
  identical(plan$role, "select") && identical(plan$n_psu_per_zone, 1L)
}

#' First-order chances of a bridge stratum's noncertainty PSUs
#'
#' Unzoned, the remainder draws `n_draw` PSUs proportional to size. Zoned,
#' each zone draws `m` of its own PSUs proportional to size, so a PSU's
#' chance is `m * N_i / N_zone`. The one rule the disagreement check,
#' selection and the digest share.
#' @noRd
certainty_remainder_chance <- function(sizes, n_draw, zone = NULL, m = NULL) {
  share <- function(x, k) {
    if (is.finite(sum(x))) k * x / sum(x) else k * mos_shares(x)
  }
  if (is_null(zone)) {
    return(share(sizes, n_draw))
  }
  pik <- numeric(length(sizes))
  for (rows in split(seq_along(sizes), zone)) {
    pik[rows] <- share(sizes[rows], m)
  }
  pik
}

#' Resolve the per-parent take identically for execution and previews
#' @noRd
resolve_parent_draw_spec <- function(draw_spec, data, call = caller_env()) {
  if (!is_null(draw_spec$cohort_takes)) {
    return(cohort_parent_draw_spec(draw_spec, data))
  }
  plan <- draw_spec$certainty_plan
  if (!identical(plan$role, "take")) {
    return(draw_spec)
  }
  ids <- vctrs::vec_unique(data[[plan$id_var]])
  at <- register_id_positions(
    ids,
    plan$register$psu_id,
    plan$id_var,
    call = call
  )
  if (length(ids) != 1L || anyNA(at)) {
    abort_samplyr(
      "The take pool must identify exactly one PSU in the certainty plan's register.",
      class = "samplyr_error_svyplan_certainty_plan",
      call = call
    )
  }
  draw_spec$n <- as.numeric(plan$register$take_2[at])
  draw_spec
}

#' A cohort's take in one parent, sized on the whole listing
#'
#' The take replaces `frac`, and a stratified take, a table by stratum,
#' replaces the allocation, since `allocate_strata()` reads a table first.
#' @noRd
cohort_parent_draw_spec <- function(draw_spec, data) {
  takes <- draw_spec$cohort_takes
  draw_spec$cohort_takes <- NULL
  rows <- takes$table[
    vctrs::vec_in(takes$table[takes$psu_vars], data[takes$psu_vars]),
    ,
    drop = FALSE
  ]
  if (nrow(rows) == 0L) {
    return(draw_spec)
  }
  draw_spec$frac <- NULL
  if (length(takes$strata_vars) == 0L) {
    draw_spec$n <- rows$n[[1L]]
  } else {
    draw_spec$n <- rows[c(takes$strata_vars, "n")]
  }
  draw_spec
}

#' Reconcile the execution frame against a certainty plan's register
#'
#' The plan was solved for one register. A frame that disagrees on the PSU
#' set, the strata, or the sizes describes a different population, and the
#' classification and probabilities no longer apply. Runs at execute time so
#' it also covers designs that arrive by deserialization, before any RNG is
#' consumed.
#' @noRd
validate_certainty_bridge <- function(design, schedule, call = NULL) {
  for (entry in schedule$entries) {
    stage_spec <- design$stages[[entry$stage]]
    spec <- stage_spec$draw_spec$certainty_plan
    if (is_null(spec)) {
      next
    }
    if (identical(spec$role, "take")) {
      # Both stages must carry the same register.
      stage1_spec <- design$stages[[1]]$draw_spec$certainty_plan
      if (
        is_null(stage1_spec) ||
          !identical(stage1_spec$role, "select") ||
          !same_certainty_register(spec$register, stage1_spec$register)
      ) {
        abort_samplyr(
          "The take stage's certainty plan does not match the plan stage 1 selects under.",
          class = "samplyr_error_svyplan_certainty_plan",
          call = call
        )
      }
      reconcile_certainty_take(
        spec,
        frame = entry$frame,
        stage = entry$stage,
        call = call
      )
      next
    }
    # Only draw() guarantees the stored size is the plan's totals.
    held <- vapply(
      names(spec$n_psu_draw),
      function(h) sum(spec$register$certainty[spec$register$stratum == h]),
      numeric(1)
    )
    n_expected <- held + spec$n_psu_draw
    n_stored <- stage_spec$draw_spec$n
    if (
      !is.numeric(n_stored) ||
        !setequal(names(n_stored), names(n_expected)) ||
        !isTRUE(all.equal(
          unname(n_stored[names(n_expected)]),
          unname(n_expected)
        ))
    ) {
      abort_samplyr(
        "The stage size does not match the certainty plan's own totals.",
        class = "samplyr_error_svyplan_certainty_plan",
        call = call
      )
    }
    reconcile_certainty_register(
      spec,
      frame = entry$frame,
      mos_var = stage_spec$draw_spec$mos,
      stage = entry$stage,
      call = call
    )
    if (is_null(spec$n_psu_per_zone) != is_null(spec$register$zone)) {
      abort_samplyr(
        "The certainty plan's zones and its PSUs per zone disagree: one is recorded without the other.",
        class = "samplyr_error_svyplan_certainty_plan",
        call = call
      )
    }
    problem <- certainty_zoning_problem(
      spec$register,
      spec$n_psu_draw,
      spec$n_psu_per_zone
    )
    if (!is_null(problem)) {
      abort_samplyr(
        c(
          "The certainty plan's zones break the zoned design.",
          "x" = "{problem}"
        ),
        class = "samplyr_error_svyplan_certainty_plan",
        call = call
      )
    }
    check_certainty_plan_disagreement(
      spec$register,
      spec$n_psu_draw,
      method = stage_spec$draw_spec$method,
      zone_m = spec$n_psu_per_zone,
      call = call
    )
  }
  invisible(NULL)
}

#' Reconcile a take stage's frame against the register
#'
#' By the time the take stage runs, stage 1 has selected, so the frame's
#' PSUs are a subset of the register rather than all of it. There is no MOS
#' column at this stage, and the stratum column need not travel to a
#' listing frame. What must hold is that every PSU present is one the plan
#' knows, in the stratum the plan states.
#' @noRd
reconcile_certainty_take <- function(spec, frame, stage, call = NULL) {
  if (!spec$id_var %in% names(frame)) {
    # The pool split refuses a missing parent id itself.
    return(invisible(NULL))
  }
  refuse <- function(...) {
    abort_samplyr(
      c(
        "The frame does not match the certainty plan's register at stage {stage}.",
        ...,
        "i" = "The plan was solved for that register; refit it for this frame with {.code svyplan::n_alloc_joint()}."
      ),
      class = "samplyr_error_certainty_register_mismatch",
      call = call
    )
  }

  # A missing id, NA or a value its class declares missing such as a code
  # of haven's labelled_spss, names no PSU, and refitting cannot help.
  n_lost <- sum(is.na(frame[[spec$id_var]]))
  if (n_lost > 0) {
    abort_samplyr(
      c(
        "The frame does not match the certainty plan's register at stage {stage}.",
        "x" = "{.field {spec$id_var}} is missing in {n_lost} row{?s} of the frame, as {.code NA} or as a value its class declares missing.",
        "i" = "A row without a PSU id belongs to no PSU of the register. Give it its PSU's id, or drop it."
      ),
      class = "samplyr_error_certainty_register_mismatch",
      call = call
    )
  }
  register <- spec$register
  ids <- vctrs::vec_slice(
    frame[[spec$id_var]],
    unique_key_loc(frame, spec$id_var)
  )
  extra <- ids[is.na(
    register_id_positions(ids, register$psu_id, spec$id_var, call = call)
  )]
  if (length(extra) > 0) {
    refuse(
      "x" = "Frame PSU {.val {shown_values(extra)}} {cli::qty(length(extra))}{?is/are} not in the register."
    )
  }
  if (spec$strata_var %in% names(frame)) {
    seen <- first_register_rows(frame, spec$id_var, spec$strata_var)
    at <- register_id_positions(
      seen$psu_id,
      register$psu_id,
      spec$id_var,
      call = call
    )
    moved <- !labels_name_strata(
      register$stratum[at],
      frame[[spec$strata_var]],
      keys = seen$stratum
    )
    if (any(moved)) {
      refuse(
        "x" = "PSU {.val {shown_values(seen$psu_id[moved])}} {cli::qty(sum(moved))}{?is/are} in a different stratum than the register states."
      )
    }
  }
  invisible(NULL)
}

#' The distinct PSU, stratum and MOS values of a frame, as the register
#' states them
#'
#' Deduplicates the frame's own columns first, through the execution's key
#' cache, then the coerced values of those rows. The result is the
#' deduplication of the coerced columns over every row: a value's first
#' appearance is also the first appearance of the columns it came from.
#' @noRd
first_register_rows <- function(frame, id_var, strata_var, mos_var = NULL) {
  loc <- unique_key_loc(frame, unique(c(id_var, strata_var, mos_var)))
  seen <- data.frame(
    psu_id = vctrs::vec_slice(frame[[id_var]], loc),
    # Key text, which as.character() would write under getOption("scipen").
    stratum = key_value_text(vctrs::vec_slice(frame[[strata_var]], loc)),
    stringsAsFactors = FALSE
  )
  if (!is_null(mos_var)) {
    seen$N <- as.numeric(vctrs::vec_slice(frame[[mos_var]], loc))
  }
  vctrs::vec_unique(seen)
}

#' @noRd
reconcile_certainty_register <- function(
  spec,
  frame,
  mos_var,
  stage,
  call = NULL
) {
  refuse <- function(...) {
    abort_samplyr(
      c(
        "The frame does not match the certainty plan's register at stage {stage}.",
        ...,
        "i" = "The plan was solved for that register; refit it for this frame with {.code svyplan::n_alloc_joint()}."
      ),
      class = "samplyr_error_certainty_register_mismatch",
      call = call
    )
  }

  seen <- first_register_rows(frame, spec$id_var, spec$strata_var, mos_var)

  dup <- unique(seen$psu_id[duplicated(seen$psu_id)])
  if (length(dup) > 0) {
    refuse(
      "x" = "PSU {.val {shown_values(dup)}} {cli::qty(length(dup))}carr{?ies/y} more than one stratum or MOS value in the frame, and the register states exactly one."
    )
  }

  register <- spec$register
  at <- register_id_positions(
    seen$psu_id,
    register$psu_id,
    spec$id_var,
    call = call
  )
  missing_psu <- register$psu_id[!seq_len(nrow(register)) %in% at]
  if (length(missing_psu) > 0) {
    refuse(
      "x" = "Register PSU {.val {shown_values(missing_psu)}} {cli::qty(length(missing_psu))}{?is/are} absent from the frame."
    )
  }
  extra <- unique(seen$psu_id[is.na(at)])
  if (length(extra) > 0) {
    refuse(
      "x" = "Frame PSU {.val {shown_values(extra)}} {cli::qty(length(extra))}{?is/are} not in the register."
    )
  }

  moved <- !labels_name_strata(
    register$stratum[at],
    frame[[spec$strata_var]],
    keys = seen$stratum
  )
  if (any(moved)) {
    refuse(
      "x" = "PSU {.val {shown_values(seen$psu_id[moved])}} {cli::qty(sum(moved))}{?is/are} in a different stratum than the register states."
    )
  }
  off <- seen$N != register$N[at]
  if (any(off)) {
    refuse(
      "x" = "The MOS of PSU {.val {shown_values(seen$psu_id[off])}} does not equal the register's {.code N}.",
      "i" = "The bridge requires {.arg mos} on the register's own scale, exactly."
    )
  }
  invisible(NULL)
}

#' Variance components from an executed sample
#'
#' Estimate design-based variance components (B, W, icc, k) from a
#' `tbl_sample`, for planning the next round with
#' [svyplan::n_cluster()]. The method extracts everything the
#' estimation needs from the sample's design columns, applying two
#' conventions that are easy to get wrong by hand:
#'
#' - The components are weighted by the per-stage weights below stage 1,
#'   never the compound `.weight`, whose stage-1 factor would overstate
#'   every cluster size. Under one clustered stage that is their product.
#'   Under two, svyplan takes the second clustered stage's weight and the
#'   element stage's (one when the elements are taken whole) as two
#'   columns, which its element-stage correction reads apart.
#' - For an unequal-probability first stage, per-PSU shares are derived from the
#'   stage-1 weights and normalized to sum to 1 over the sampled PSUs (per
#'   stratum when the first stage is stratified). For an equal-probability first
#'   stage the SRS path applies. See the Details of [svyplan::varcomp()].
#'
#' The decomposition covers the clustered stages plus the sample rows as
#' elements: one clustered stage gives 2-stage components, two give 3-stage.
#' Deeper designs are refused. Estimate the top stages and fold the rest into a
#' design effect. With-replacement (WR/PMR) stages treat each draw as an
#' independent unit, keyed by the `.draw_k` column as in [as_svydesign()]: a
#' cluster hit twice enters the decomposition twice, with its share counted per
#' draw. Two-phase samples are refused: the nested decomposition does not model
#' phase sampling. So is a sample whose reserve is not settled, whose weights
#' describe the whole list. Certainty PSUs are refused: self-representing PSUs
#' contribute no between-PSU variance and belong in their own stratum, so
#' estimate components on the probability part of the design.
#'
#' Variance-component estimation should use this method on the
#' `tbl_sample` directly, not [as_svydesign()]: the exported design
#' carries the compound weight and encodes stage probabilities in
#' fpc conventions that `varcomp` cannot see.
#'
#' @param x A `tbl_sample` with at least one executed clustered stage.
#' @param ... The outcome as a one-sided formula, e.g.
#'   `varcomp(x, ~y)`, mirroring the survey.design method. The expression
#'   is evaluated on the sample, so `~log(y)` analyzes the log of `y`, and
#'   every variable it names must be a column of the sample. Nothing else
#'   belongs here, and `strata` is matched by exact name.
#' @param strata Optional one-sided formula over columns of the sample,
#'   such as `~region` or `~interaction(region, urban_rural)`, to estimate
#'   per-stratum components by, when the first stage was not stratified. Stage-1
#'   design strata are picked up automatically. Combining them with `strata` is
#'   an error, because per-stratum components crossed with design strata are
#'   ambiguous.
#' @param estimator The estimator the components describe, passed to
#'   [svyplan::varcomp()]: `"expansion"` (default) for an estimated total, or
#'   `"ratio"` for a mean or a proportion, an estimated total over an
#'   estimated number of units. The two differ only when PSU sizes vary and
#'   PSUs are not drawn proportional to size.
#'
#' @return A `svyplan_varcomp` object. Pass it as `icc` to
#'   [svyplan::n_cluster()]. Use [as.data.frame()] to export either the
#'   one-row unstratified components or the per-stratum component table.
#'   Its `$diagnostics` table says whether the sample identifies each
#'   between component, and svyplan warns when it does not. See the
#'   Details of [svyplan::varcomp()].
#'
#' @examples
#' # Two-stage sample: 12 of 24 clusters by PPS, 4 persons per cluster
#' set.seed(7)
#' frame <- data.frame(
#'   cl = rep(sprintf("c%02d", 1:24), each = 5),
#'   size = rep(rep(c(80, 120, 160, 200), 6), each = 5),
#'   y = rnorm(120) + rep(rnorm(24, sd = 0.5), each = 5)
#' )
#' sam <- sampling_design() |>
#'   add_stage("Clusters") |> cluster_by(cl) |>
#'   draw(n = 12, method = "pps_brewer", mos = size) |>
#'   add_stage("Units") |> draw(n = 4) |>
#'   execute(frame, seed = 11)
#'
#' vc <- varcomp(sam, ~y)
#' vc
#' as.data.frame(vc)
#'
#' # Feed the components into next-round cluster planning
#' svyplan::n_cluster(stage_cost = c(500, 50), icc = vc,
#'                    budget = 100000)
#'
#' @seealso [svyplan::varcomp()] for the estimator and its
#'   conventions, [svyplan::n_cluster()] for planning with the result
#'
#' @name varcomp.tbl_sample
#' @aliases varcomp
#' @importFrom svyplan varcomp
#' @export
svyplan::varcomp

#' Evaluate a varcomp() formula on the sample
#'
#' The expression is evaluated, as svyplan's `varcomp()` evaluates it, so
#' `~log(y)` is the log of `y`. Every variable it names must be a column of
#' the sample, so that one missing from the sample is not read from the
#' calling environment instead.
#' @noRd
varcomp_formula_values <- function(fml, x, what, call = caller_env()) {
  data <- as.data.frame(x)
  vars <- all.vars(fml)
  missing <- setdiff(vars, names(data))
  if (length(vars) == 0L || length(missing) > 0L) {
    abort_samplyr(
      c(
        "{what} must be computed from columns of the sample.",
        "x" = if (length(missing) > 0L) {
          "Not in the sample: {.var {missing}}."
        } else {
          "The formula names no column."
        }
      ),
      class = "samplyr_error_varcomp_formula",
      call = call
    )
  }
  values <- tryCatch(
    rlang::eval_tidy(rlang::f_rhs(fml), data = data, env = rlang::f_env(fml)),
    error = function(e) {
      abort_samplyr(
        c(
          "{what} could not be computed on the sample.",
          "x" = "{conditionMessage(e)}"
        ),
        class = "samplyr_error_varcomp_formula",
        call = call
      )
    }
  )
  if (length(values) != nrow(data)) {
    abort_samplyr(
      "{what} must give one value per row of the sample, not
       {length(values)}.",
      class = "samplyr_error_varcomp_formula",
      call = call
    )
  }
  values
}

#' Refuse anything in varcomp()'s dots but the outcome formula
#'
#' `varcomp()` inherits its `...` from the generic, where the outcome is
#' positional, and forwards nothing. Its own `strata` and `estimator` follow the
#' `...` and are therefore matched exactly, so `strat = ~region` lands in `...`,
#' is ignored, and a stratified decomposition comes back unstratified with no
#' sign that anything was dropped.
#'
#' @param dots The caller's `...`, captured with `enquos()`. Names are read
#'   without forcing the values.
#' @noRd
check_varcomp_dots <- function(dots, call = rlang::caller_env()) {
  nms <- names(dots) %||% rep("", length(dots))

  named <- which(nzchar(nms))
  if (length(named) > 0) {
    suggestion <- suggest_reserved_arg(
      nms[[named[[1]]]],
      c("strata", "estimator")
    )
    advice <- if (!is_null(suggestion)) {
      cli::format_inline("Did you mean {.arg {suggestion}}?")
    } else {
      cli::format_inline(
        "{.fn varcomp} takes the outcome formula, then {.arg strata} and
         {.arg estimator} by name."
      )
    }
    abort_samplyr(
      c(
        "{.fn varcomp} received an unexpected argument.",
        "x" = cli_literal(cli::format_inline(
          "{.arg {nms[[named[[1]]]]}} is not an argument of {.fn varcomp}."
        )),
        "i" = advice
      ),
      class = "samplyr_error_unknown_argument",
      call = call
    )
  }

  if (length(dots) > 1L) {
    abort_samplyr(
      c(
        "{.fn varcomp} takes one outcome formula, not {length(dots)}.",
        "i" = "To estimate components by stratum, name the argument:
               {.code varcomp(x, ~y, strata = ~region)}."
      ),
      class = "samplyr_error_unnamed_argument",
      call = call
    )
  }

  invisible(NULL)
}

#' @rdname varcomp.tbl_sample
#' @references
#' Hansen, M. H., Hurwitz, W. N. and Madow, W. G. (1953). *Sample Survey
#' Methods and Theory*, vol. 1. Wiley.
#'
#' Valliant, R., Dever, J. A. and Kreuter, F. (2018). *Practical Tools for
#' Designing and Weighting Survey Samples*, 2nd ed., ch. 9. Springer.
#'
#' @family diagnostics
#' @export
varcomp.tbl_sample <- function(
  x,
  ...,
  strata = NULL,
  estimator = c("expansion", "ratio")
) {
  check_single_replicate(x, "varcomp")
  check_sample_unmodified(x, "varcomp")
  check_reserve_settled(x, "varcomp", action = "decompose the variance of")
  check_weight_contract_varcomp(x, "varcomp")

  metadata <- attr(x, "metadata") %||% list()
  if (!is_null(metadata$prev_phase)) {
    abort_samplyr(
      c(
        "{.fn varcomp} does not support two-phase samples.",
        "i" = "The decomposition assumes nested stages. Phase sampling
               is not a stage. Estimate components on each phase
               separately."
      ),
      class = "samplyr_error_varcomp_two_phase"
    )
  }

  quos <- enquos(...)
  check_varcomp_dots(quos)
  estimator <- with_error_class(
    rlang::arg_match(estimator),
    "samplyr_error_varcomp_argument"
  )

  # Force dots here so a positional outcome gets a contract error, not lookup.
  outcome_label <- if (length(quos) >= 1) as_label(quos[[1]]) else ""
  # Capture the caller before entering the handler frame.
  vc_frame <- environment()
  dots <- tryCatch(
    list(...),
    error = function(e) {
      abort_samplyr(
        c(
          "{.fn varcomp} takes the outcome as a one-sided formula:
           {.code varcomp(x, ~y)}.",
          "x" = "{.code {outcome_label}} could not be evaluated:
                 {conditionMessage(e)}",
          "i" = "A bare column name is not a formula. Write
                 {.code ~{outcome_label}}."
        ),
        class = "samplyr_error_varcomp_formula",
        call = vc_frame
      )
    }
  )

  fml <- if (length(dots) >= 1) dots[[1]] else NULL
  if (!inherits(fml, "formula") || length(fml) != 2L) {
    abort_samplyr(
      "Pass the outcome as a one-sided formula: {.code varcomp(x, ~y)}.",
      class = "samplyr_error_varcomp_formula"
    )
  }
  y <- varcomp_formula_values(fml, x, "The outcome")
  if (!is.numeric(y) && !is.logical(y)) {
    abort_samplyr(
      "The outcome must be numeric.",
      class = "samplyr_error_varcomp_formula"
    )
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  k1 <- stages_executed[1]

  # Use ancestor-qualified clusters as decomposition levels.
  clustered <- stages_executed[vapply(
    stages_executed,
    function(k) !is_null(design$stages[[k]]$clusters),
    logical(1)
  )]
  if (length(clustered) == 0) {
    abort_samplyr(
      c(
        "{.fn varcomp} needs a clustered sample.",
        "i" = "The decomposition estimates between- and within-cluster
               components. This sample has no {.fn cluster_by} stage."
      ),
      class = "samplyr_error_varcomp_unclustered"
    )
  }
  if (length(clustered) > 2) {
    abort_samplyr(
      c(
        "{.fn varcomp} decomposes at most 3 stages (2 clustered stages
         above the elements). This sample has {length(clustered)}.",
        "i" = "Estimate components for the top stages and fold deeper
               stages into a design effect."
      ),
      class = "samplyr_error_varcomp_stages"
    )
  }
  stage_key <- function(k) {
    # WR/PMR occurrences are keyed by draw index, qualified by their pool.
    draw_col <- paste0(".draw_", k)
    if (
      is_multi_hit_method(design$stages[[k]]$draw_spec) &&
        draw_col %in% names(x)
    ) {
      vars <- c(
        intersect(collect_ancestor_cluster_vars(design, k), names(x)),
        intersect(design$stages[[k]]$strata$vars, names(x)),
        draw_col
      )
      if (length(vars) == 1L) {
        return(x[[draw_col]])
      }
      return(make_group_key(x, vars))
    }
    vars <- unique(c(
      intersect(collect_ancestor_cluster_vars(design, k), names(x)),
      design$stages[[k]]$clusters$vars
    ))
    if (length(vars) == 1L) x[[vars]] else make_group_key(x, vars)
  }
  stage_ids <- lapply(clustered, stage_key)
  psu_key <- stage_ids[[1]]
  if (!any(duplicated(psu_key))) {
    abort_samplyr(
      c(
        "{.fn varcomp} needs elements below the first-stage clusters.",
        "i" = "Every row is its own cluster here, so within-cluster
               components are undefined."
      ),
      class = "samplyr_error_varcomp_unclustered"
    )
  }

  spec1 <- design$stages[[k1]]$draw_spec
  equal_prob <- spec1$method %in%
    equal_prob_methods ||
    identical(spec1$method_variance, "srs") ||
    (is_balanced_method(spec1) && is_null(spec1$mos))

  # Certainty PSUs contribute no between-PSU component and are not normalized.
  cert_col <- paste0(".certainty_", k1)
  if (cert_col %in% names(x) && any(x[[cert_col]])) {
    abort_samplyr(
      c(
        "The first stage holds certainty selections. {.fn varcomp}
         covers probability PSUs only.",
        "i" = "Self-representing PSUs contribute no between-PSU
               variance and act as their own strata. Estimate the
               components on a design without certainty selections,
               and handle the certainty stratum separately."
      ),
      class = "samplyr_error_varcomp_certainty"
    )
  }

  # Within-PSU weights multiply stages below stage 1. Under two clustered
  # stages, svyplan takes the second's and the element stage's apart.
  later <- stages_executed[-1]
  weight_of <- function(stages) {
    if (length(stages) == 0L) {
      return(rep(1, nrow(x)))
    }
    Reduce(`*`, lapply(stages, function(k) x[[paste0(".weight_", k)]]))
  }
  w_within <- if (length(clustered) == 2L) {
    cbind(
      weight_of(later[later <= clustered[2]]),
      weight_of(later[later > clustered[2]])
    )
  } else {
    weight_of(later)
  }

  # Stage-1 strata (design) or the user's stratification, not both.
  strata_vec <- NULL
  design_strata <- design$stages[[k1]]$strata$vars
  if (!is_null(strata) && !is_null(design_strata)) {
    abort_samplyr(
      c(
        "The first stage is stratified by
         {.var {design_strata}}. A {.arg strata} argument would cross
         two stratifications.",
        "i" = "Design strata are picked up automatically. For other
               splits, derive per-domain samples and estimate each."
      ),
      class = "samplyr_error_varcomp_strata"
    )
  }
  if (!is_null(design_strata)) {
    strata_vec <- if (length(design_strata) == 1L) {
      x[[design_strata]]
    } else {
      make_group_key(x, design_strata)
    }
  } else if (!is_null(strata)) {
    if (!inherits(strata, "formula") || length(strata) != 2L) {
      abort_samplyr(
        "{.arg strata} must be a one-sided formula, such as {.code ~region}.",
        class = "samplyr_error_varcomp_formula"
      )
    }
    strata_vec <- varcomp_formula_values(strata, x, "{.arg strata}")
  }

  # Recover unequal-probability stage-1 shares from stage weights.
  prob <- NULL
  if (!equal_prob) {
    pi1 <- 1 / x[[paste0(".weight_", k1)]]
    spread_in_psu <- tapply(pi1, psu_key, function(v) diff(range(v)))
    if (any(spread_in_psu > 1e-9 * max(pi1))) {
      abort_samplyr(
        "Stage-1 weights vary within a first-stage cluster. The design
         columns are inconsistent.",
        class = "samplyr_error_modified_sample"
      )
    }
    first_of_psu <- !duplicated(psu_key)
    psu_pi <- pi1[first_of_psu]
    psu_stratum <- if (is_null(strata_vec)) {
      rep("all", sum(first_of_psu))
    } else {
      as.character(strata_vec)[first_of_psu]
    }
    share <- psu_pi / stats::ave(psu_pi, psu_stratum, FUN = sum)
    prob <- share[match(psu_key, psu_key[first_of_psu])]
  }

  svyplan::varcomp(
    y,
    stage_id = stage_ids,
    prob = prob,
    weights = w_within,
    strata = strata_vec,
    estimator = estimator
  )
}
