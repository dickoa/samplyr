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

#' Build the bridge spec that a certainty plan passes to draw()
#'
#' Extracts plain data only, never the svyplan object: the register with its
#' classification and sample sizes, the per-stratum remainder draw, and
#' provenance. Every setting defined by the plan is rejected as a draw()
#' argument, and the plan-level disagreement check runs here so a design that
#' cannot be fielded stops with an error at build time as well as at the
#' execute gate.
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
      "A certainty plan requires the stage to be stratified by the stratum variable of the plan.",
      "i" = "Use {.fn stratify_by} with the single variable whose values match {.code stratum} in the register."
    )
  }
  if (length(strata_vars) > 1L) {
    refuse(
      "A certainty plan requires a stage stratified by one variable, and this stage is stratified by {.val {strata_vars}}.",
      "i" = "Stratify by the column from which the plan was built, for example a combined {.code paste(region, urban_rural)}, whose values match {.code stratum} in the register."
    )
  }
  if (length(cluster_vars) != 1L) {
    refuse(
      "A certainty plan requires a single cluster variable at stage 1.",
      "i" = "Use {.fn cluster_by} with the variable whose values match {.code psu_id} in the register."
    )
  }
  if (!method %in% certainty_bridge_methods) {
    refuse(
      "A certainty plan requires a PPS method of fixed size that reaches the inclusion probabilities exactly.",
      "x" = "Method {.val {method}} cannot select exactly {.code .n_psu_draw} PSUs with the probabilities of the plan.",
      "i" = "Use one of {.val {certainty_bridge_methods}}."
    )
  }
  if (!is_null(certainty_size) || !is_null(certainty_prop)) {
    refuse(
      "{.arg certainty_size} and {.arg certainty_prop} cannot accompany a certainty plan.",
      "i" = "The plan classifies the certainty PSUs, and samplyr selects them as recorded."
    )
  }
  if (!is_null(min_n) || !is_null(max_n)) {
    refuse(
      "{.arg min_n} and {.arg max_n} cannot accompany a certainty plan.",
      "i" = "The allocation is fixed by the plan, and bounds would change it."
    )
  }
  if (has_alloc) {
    refuse(
      "A certainty plan cannot be combined with {.code stratify_by(alloc = )}.",
      "i" = "The plan gives the allocation. Use {.fn stratify_by} without {.arg alloc}."
    )
  }

  register <- normalize_certainty_register(plan, refuse)

  detail <- plan$integer$detail
  needed <- c("stratum", ".n_psu_certain", ".n_psu_draw")
  if (!all(needed %in% names(detail))) {
    refuse(
      "{.code $integer$detail} of the plan must contain the columns {.val {needed}}."
    )
  }

  strata <- as.character(detail$stratum)
  n_psu_certain <- stats::setNames(as.numeric(detail$.n_psu_certain), strata)
  n_psu_draw <- stats::setNames(as.numeric(detail$.n_psu_draw), strata)

  held <- vapply(
    strata,
    function(h) sum(register$certainty[register$stratum == h]),
    numeric(1)
  )
  if (!isTRUE(all.equal(unname(held), unname(n_psu_certain)))) {
    refuse(
      "The register and {.code $integer$detail} of the plan give different numbers of certainty PSUs.",
      "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
    )
  }

  zone_m <- plan$params$n_psu_per_zone
  if (is_null(zone_m) != is_null(register$zone)) {
    refuse(
      "The plan records zones without {.code n_psu_per_zone}, or {.code n_psu_per_zone} without zones.",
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
      ".n_zone" %in%
        names(detail) &&
        !isTRUE(all.equal(
          as.numeric(detail$.n_zone) * zone_m,
          unname(n_psu_draw)
        ))
    ) {
      refuse(
        "In {.code $integer$detail} of the plan, {.code .n_psu_draw} is not {zone_m} PSU{?s} per zone.",
        "i" = "The plan object is inconsistent. Rebuild it with {.code svyplan::n_alloc_joint()}."
      )
    }
  }
  problem <- certainty_zoning_problem(register, n_psu_draw, zone_m)
  if (!is_null(problem)) {
    refuse(
      "The zones of the plan do not form a valid zoned design.",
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

#' The nominal sample size below the PSUs with which a certainty plan was
#' fitted
#'
#' Provenance only: the sample size fielded in each PSU is the register's
#' `.take_2`, which differs from the nominal size for a certainty PSU. The
#' nominal size is `$integer$detail$.take_2` per stratum, for a solved or a
#' fixed size. NA when the plan has none.
#' @noRd
certainty_nominal_take <- function(plan, strata) {
  detail <- plan$integer$detail
  if (is_null(detail$.take_2)) {
    return(rep(NA_real_, length(strata)))
  }
  as.numeric(detail$.take_2[match(strata, as.character(detail$stratum))])
}

#' The first way a register breaks its zones or variance strata, or NULL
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

#' The first way a register breaks the variance strata, or NULL
#'
#' A plan drawing one PSU per zone fixes, before selection, the groups of
#' zones in which its variance is collapsed. `variance_stratum` is constant
#' within a zone, numbered from 1, and each group contains two or three
#' zones. A plan with a single zone in total has one group of one zone. Other
#' plans have no groups.
#' @noRd
certainty_pair_problem <- function(register, m) {
  group <- register$variance_stratum
  if (is_null(group)) {
    if (identical(m, 1L)) {
      return(cli::format_inline(
        "The plan selects one PSU per zone, so it must record the variance stratum of each zone in {.code .variance_stratum}."
      ))
    }
    return(NULL)
  }
  if (!identical(m, 1L)) {
    return(cli::format_inline(
      "The plan records variance strata in {.code .variance_stratum}, which only a plan that selects one PSU per zone has."
    ))
  }
  zone <- register$zone
  if (!identical(is.na(group), is.na(zone))) {
    bad <- register$psu_id[is.na(group) != is.na(zone)]
    return(cli::format_inline(
      "PSU {.val {shown_values(bad)}} {cli::qty(length(bad))}{?has/have} a zone without a variance stratum, or a variance stratum without a zone."
    ))
  }
  zoned <- !is.na(zone)
  cells <- unique(data.frame(
    stratum = register$stratum[zoned],
    zone = zone[zoned],
    variance_stratum = group[zoned],
    stringsAsFactors = FALSE
  ))
  split_zone <- duplicated(cells[c("stratum", "zone")])
  if (any(split_zone)) {
    at <- which(split_zone)[1]
    return(cli::format_inline(
      "Zone {.val {cells$zone[at]}} of stratum {.val {cells$stratum[at]}} is split between variance strata."
    ))
  }
  groups <- sort(unique(cells$variance_stratum))
  if (!identical(as.numeric(groups), as.numeric(seq_along(groups)))) {
    return(cli::format_inline(
      "The variance strata must be numbered from 1 without gaps, but they are {.val {groups}}."
    ))
  }
  if (nrow(cells) == 1L) {
    return(NULL)
  }
  size <- tabulate(cells$variance_stratum, length(groups))
  bad <- which(size < 2L | size > 3L)
  if (length(bad) > 0) {
    return(cli::format_inline(
      "Variance stratum {.val {bad[1]}} has {size[bad[1]]} zone{?s}, and each variance stratum requires two or three zones."
    ))
  }
  NULL
}

#' The first way a register breaks the zoned design, or NULL
#'
#' The remainder of a sampled stratum is cut into `n_psu_draw / m` zones,
#' numbered from 1, each containing more than `m` PSUs, because a zone of
#' `m` or fewer is a census and its PSUs are certainty PSUs. Certainty PSUs
#' and the remainder of a stratum with no draw have no zone. Read from the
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
          "Stratum {.val {h}} has zones, but no PSU is selected in it."
        ))
      }
      next
    }
    if (anyNA(z)) {
      return(cli::format_inline(
        "In stratum {.val {h}}, PSUs are selected, but {sum(is.na(z))} of its noncertainty PSU{?s} {?has/have} no zone."
      ))
    }
    n_zone <- draw_h %/% m
    if (draw_h != n_zone * m || !setequal(z, seq_len(n_zone))) {
      return(cli::format_inline(
        "In stratum {.val {h}}, {.val {draw_h}} PSUs are selected, which requires zones 1 to {.val {draw_h / m}}, but its zones are {.val {sort(unique(z))}}."
      ))
    }
    small <- which(tabulate(z, n_zone) <= m)
    if (length(small) > 0) {
      return(cli::format_inline(
        "In stratum {.val {h}}, {length(small)} zone{?s} ({.val {small}}) {cli::qty(length(small))}{?has/have} {.val {m}} or fewer PSUs, so every PSU of {cli::qty(length(small))}{?that zone/those zones} would be selected."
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
      "The register of the certainty plan must contain {.code psu_id}, to match its PSUs to a frame.",
      "i" = "Rebuild the plan with a {.code psu_id} column in the register: {.code svyplan::n_alloc_joint(..., psu = )}."
    )
  }
  if (is_null(register$.take_2)) {
    refuse(
      "The register of the certainty plan must contain the number of units per PSU, {.code .take_2}.",
      "i" = "Rebuild the plan with {.code svyplan::n_alloc_joint(..., psu = )}, which records these numbers in {.code $psu}."
    )
  }
  if (anyDuplicated(register$psu_id)) {
    refuse("The {.code psu_id} values of the register must be unique.")
  }
  out <- data.frame(
    psu_id = register$psu_id,
    stratum = as.character(register$stratum),
    N = as.numeric(register$N),
    certainty = as.logical(register$.certainty),
    take_2 = as.numeric(register$.take_2),
    stringsAsFactors = FALSE
  )
  if (!is_null(register$.zone)) {
    zone <- register$.zone
    if (!is.numeric(zone) || any(!is.na(zone) & zone != floor(zone))) {
      refuse("The zones of the register must be whole numbers.")
    }
    out$zone <- as.integer(zone)
  }
  if (!is_null(register$.variance_stratum)) {
    group <- register$.variance_stratum
    if (
      !is.numeric(group) ||
        any(!is.na(group) & (group < 1 | group != floor(group)))
    ) {
      refuse(
        "The variance strata of the register, {.code .variance_stratum}, must be positive whole numbers."
      )
    }
    out$variance_stratum <- as.integer(group)
  }
  out
}

#' Whether two stored registers are the same plan's
#'
#' Whole numbers are read back from a design file as integers, and factors as
#' their labels, so `psu_id` is compared by value, an integer equal to a double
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
    # 64-bit ids are compared on their bits, since two bit patterns read as NaN.
    # Missing ids are compared separately, so an unconvertible id never matches.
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

#' Build the `take` spec that a certainty plan passes to the draw() of its
#' `take` stage
#'
#' The `take` stage applies the plan's per-PSU sample sizes inside the PSUs
#' selected at a bridged stage 1, at stage 2 or below stages that keep one unit
#' of each PSU, so it requires that stage and the same plan. Within-PSU
#' stratification is allowed only with an `alloc` method: samplyr's scalar size
#' at a stratified stage means n per stratum, so a stratification alone would
#' draw the PSU sample size in every cell without a warning, whereas `alloc` is
#' the grammar's way of dividing a stage total.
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
  refuse <- function(..., envir = parent.frame()) {
    abort_samplyr(
      c(...),
      class = "samplyr_error_svyplan_certainty_plan",
      call = call,
      envir = envir
    )
  }

  stage1 <- design$stages[[1]]$draw_spec$certainty_plan
  if (is_null(stage1) || !identical(stage1$role, "select")) {
    refuse(
      "At the stage where units are sampled within PSUs, a certainty plan requires the same plan at stage 1.",
      "i" = "Pass {.code n = plan} at a clustered and stratified stage 1 first. The numbers of units per PSU are planned for that selection."
    )
  }
  register <- normalize_certainty_register(plan, refuse)
  if (!same_certainty_register(register, stage1$register)) {
    refuse(
      "The plan at stage {stage} must be the plan of stage 1.",
      "i" = "Pass the same fitted plan at both stages."
    )
  }
  check_certainty_take_args(
    clustered = clustered,
    method = method,
    mos = mos,
    frac = frac,
    certainty_size = certainty_size,
    certainty_prop = certainty_prop,
    min_n = min_n,
    max_n = max_n,
    strata_vars = strata_vars,
    has_alloc = has_alloc,
    refuse = refuse
  )

  spec <- stage1
  spec$role <- "take"
  spec
}

#' The arguments rejected at a certainty plan's `take` stage
#'
#' Shared by [draw()] and the design-file reader, which can read a `take` stage
#' that the builders never made.
#' @noRd
check_certainty_take_args <- function(
  clustered,
  method,
  mos,
  frac,
  certainty_size,
  certainty_prop,
  min_n,
  max_n,
  strata_vars,
  has_alloc,
  refuse
) {
  if (clustered) {
    refuse(
      "At the stage where units are sampled within PSUs, a certainty plan
       requires elements, not clusters.",
      "i" = "Remove {.fn cluster_by} at this stage. The plan gives the number
             of elements in each PSU."
    )
  }
  if (!method %in% c("srswor", "systematic")) {
    refuse(
      "At the stage where units are sampled within PSUs, a certainty plan
       requires a method with equal probabilities.",
      "x" = "Method {.val {method}} does not have equal probabilities.",
      "i" = "Use {.val srswor} or {.val systematic}."
    )
  }
  if (!is_null(mos)) {
    refuse(
      "{.arg mos} cannot be used with a certainty plan at the stage where
       units are sampled within PSUs."
    )
  }
  if (!is_null(frac)) {
    refuse(
      "{.arg frac} cannot be used with a certainty plan.",
      "i" = "The plan gives the number of units in each PSU."
    )
  }
  if (!is_null(certainty_size) || !is_null(certainty_prop)) {
    refuse(
      "{.arg certainty_size} and {.arg certainty_prop} cannot be used with a certainty plan."
    )
  }
  if (!is_null(min_n) || !is_null(max_n)) {
    refuse(
      "{.arg min_n} and {.arg max_n} cannot be used with a certainty plan.",
      "i" = "The numbers of units per PSU are fixed by the plan, and bounds would change them."
    )
  }
  if (!is_null(strata_vars) && !has_alloc) {
    refuse(
      "A stratified stage where units are sampled within PSUs requires {.arg alloc} with a certainty plan.",
      "x" = "Without {.arg alloc}, a single size is the size of each stratum, so the number of units of each PSU would be selected in every stratum.",
      "i" = "Give the allocation method with {.code stratify_by(..., alloc = )}. The number of units of each PSU is the total that it allocates."
    )
  }

  invisible(NULL)
}

#' Stop with an error for a decoded `take` stage that [draw()] would reject
#'
#' A plan applies to the selection of PSUs at stage 1 and to the sample size
#' of a later stage, so a role at another stage is rejected too.
#' @noRd
check_decoded_certainty_take <- function(stages, call = caller_env()) {
  refuse <- function(..., envir = parent.frame()) {
    abort_samplyr(
      c(...),
      class = "samplyr_error_svyplan_certainty_plan",
      call = call,
      envir = envir
    )
  }
  for (i in seq_along(stages)) {
    plan <- stages[[i]]$draw_spec$certainty_plan
    if (is_null(plan)) {
      next
    }
    expected <- if (i == 1L) "select" else "take"
    if (!identical(plan$role, expected)) {
      refuse(
        "Stage {i}: a certainty plan has role {.val {plan$role}}.",
        "i" = "The role is {.val select} at stage 1, where the PSUs are
               selected, and {.val take} at the later stage where units are
               sampled within PSUs."
      )
    }
    if (i == 1L) {
      next
    }
    stage1 <- stages[[1L]]$draw_spec$certainty_plan
    if (
      !identical(stage1$role, "select") ||
        !same_certainty_register(plan$register, stage1$register)
    ) {
      refuse(
        "Stage {i}: a certainty plan at the stage where units are sampled
         within PSUs requires the same plan at stage 1."
      )
    }
    draw <- stages[[i]]$draw_spec
    check_certainty_take_args(
      clustered = !is_null(stages[[i]]$clusters),
      method = draw$method,
      mos = draw$mos,
      frac = draw$frac,
      certainty_size = draw$certainty_size,
      certainty_prop = draw$certainty_prop,
      min_n = draw$min_n,
      max_n = draw$max_n,
      strata_vars = stages[[i]]$strata$vars,
      has_alloc = !is_null(stages[[i]]$strata$alloc),
      refuse = refuse
    )
  }
  invisible(NULL)
}

#' Do the stages between the PSUs and a stage keep one unit of each PSU?
#'
#' A certainty plan's per-PSU sample size is then the sample size inside the
#' one unit kept in each selected PSU, such as a segment of a large EA. A
#' stratified stage has one unit selected per stratum, so more than one per
#' parent.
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
        !is_random_size_method(stage$draw_spec) &&
        is.numeric(n) &&
        length(n) == 1L &&
        isTRUE(n == 1)
    },
    logical(1)
  ))
}

#' Stop with an error for a plan whose executable selection rule caps a
#' noncertainty PSU
#'
#' The plan fixes its certainty PSUs, and the probabilities of the fielded
#' remainder are `n_psu_draw * N_i / sum(N_rest)`, or in a zoned plan
#' `m * N_i / N_zone` within each zone. svyplan plans a remainder in which no
#' PSU reaches probability one, but in a plan edited or built elsewhere the
#' largest noncertainty PSU can reach it. Fielding it would change the plan
#' without a warning, so the check runs before any random number is used,
#' from the register alone.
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
          "The certainty classification of the plan does not match the inclusion probabilities of the selection.",
          "x" = "{where} by {.val {method}}, PSU {.val {shown_values(ids, Inf)}} {cli::qty(length(ids))}{?has/have} an inclusion probability of at least one, but the plan classifies {cli::qty(length(ids))}{?it/them} as noncertainty.",
          "i" = "Mark the PSU in the {.code certainty} column of the register and fit the plan again with {.code svyplan::n_alloc_joint()}."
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
#' labels, a factor and its levels alike. Base R compares a number with a
#' label as text, which writes 100000 as "1e+05", so the match would depend
#' on the size of the ids. Ids that are numbers on one side and labels on the
#' other stop with an error. A 64-bit integer id (`bit64`) is matched in its
#' type, never narrowed to a double, which would merge neighboring ids above
#' 2^53.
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
        "The PSU ids of the frame and of the register of the certainty plan
         must be of the same type.",
        "x" = "{.field {id_var}} is {.cls {class(ids)[1]}} in the frame and
               {.cls {class(register_ids)[1]}} in the register.",
        "i" = "Convert one of them, so that both contain numbers or both
               contain labels."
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
  # A missing id names no PSU, nor does one its class declares missing,
  # such as a user-missing code of haven's labelled_spss.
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

#' Is this stage a draw of one PSU per zone of a certainty plan?
#'
#' Only the selecting stage. The `take` stage has the same plan.
#' @noRd
draws_one_per_zone <- function(draw_spec) {
  plan <- draw_spec$certainty_plan
  identical(plan$role, "select") && identical(plan$n_psu_per_zone, 1L)
}

#' Is this stage drawn from the zones of a certainty plan?
#' @noRd
draws_by_zone <- function(draw_spec) {
  plan <- draw_spec$certainty_plan
  identical(plan$role, "select") && !is_null(plan$n_psu_per_zone)
}

#' Inclusion probabilities of a bridge stratum's noncertainty PSUs
#'
#' Unzoned, `n_draw` PSUs of the remainder are drawn proportional to size.
#' Zoned, `m` PSUs of each zone are drawn proportional to size, so a PSU's
#' inclusion probability is `m * N_i / N_zone`. The single rule shared by
#' the disagreement check, the selection and the digest.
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
      "Each pool of the stage where units are sampled within PSUs must identify exactly one PSU in the register of the certainty plan.",
      class = "samplyr_error_svyplan_certainty_plan",
      call = call
    )
  }
  draw_spec$n <- as.numeric(plan$register$take_2[at])
  draw_spec
}

#' A cohort's sample size in one parent, computed on the entire listing
#'
#' The sample size replaces `frac`, and a stratified sample size, a table by
#' stratum, replaces the allocation, because `allocate_strata()` reads a
#' table first.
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
      # Both stages must have the same register.
      stage1_spec <- design$stages[[1]]$draw_spec$certainty_plan
      if (
        is_null(stage1_spec) ||
          !identical(stage1_spec$role, "select") ||
          !same_certainty_register(spec$register, stage1_spec$register)
      ) {
        abort_samplyr(
          "The certainty plan at the stage where units are sampled within PSUs must be the plan of stage 1.",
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
        "The sample size of the stage must equal the totals of the certainty plan.",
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
        "The certainty plan records zones without PSUs per zone, or PSUs per zone without zones.",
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
          "The zones of the certainty plan do not form a valid zoned design.",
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

#' Reconcile a `take` stage's frame against the register
#'
#' When the `take` stage runs, stage 1 is already selected, so the frame's PSUs
#' are a subset of the register. There is no MOS column at this stage, and a
#' listing frame does not require the stratum column. Every PSU present must be
#' in the plan's register, in the stratum that the plan states.
#' @noRd
reconcile_certainty_take <- function(spec, frame, stage, call = NULL) {
  if (!spec$id_var %in% names(frame)) {
    # The pool split rejects a missing parent id.
    return(invisible(NULL))
  }
  refuse <- function(...) {
    abort_samplyr(
      c(
        "The frame does not match the register of the certainty plan at stage {stage}.",
        ...,
        "i" = "The plan was computed for that register. Fit it again for this frame with {.code svyplan::n_alloc_joint()}."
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
        "The frame does not match the register of the certainty plan at stage {stage}.",
        "x" = "{.field {spec$id_var}} is missing in {n_lost} row{?s} of the frame, as {.code NA} or as a value that its class declares missing.",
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
        "x" = "PSU {.val {shown_values(seen$psu_id[moved])}} {cli::qty(sum(moved))}{?is/are} in a different stratum than in the register."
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
        "The frame does not match the register of the certainty plan at stage {stage}.",
        ...,
        "i" = "The plan was computed for that register. Fit it again for this frame with {.code svyplan::n_alloc_joint()}."
      ),
      class = "samplyr_error_certainty_register_mismatch",
      call = call
    )
  }

  seen <- first_register_rows(frame, spec$id_var, spec$strata_var, mos_var)

  dup <- unique(seen$psu_id[duplicated(seen$psu_id)])
  if (length(dup) > 0) {
    refuse(
      "x" = "PSU {.val {shown_values(dup)}} {cli::qty(length(dup))}{?has/have} more than one stratum or MOS value in the frame, and the register gives exactly one."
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
      "x" = "PSU {.val {shown_values(seen$psu_id[moved])}} {cli::qty(sum(moved))}{?is/are} in a different stratum than in the register."
    )
  }
  off <- !is.na(seen$N) & seen$N != register$N[at]
  if (any(off)) {
    refuse(
      "x" = "The MOS of PSU {.val {shown_values(seen$psu_id[off])}} does not equal {.code N} in the register.",
      "i" = "{.arg mos} must be equal to {.code N} of the register."
    )
  }
  invisible(NULL)
}

#' Variance components from an executed sample
#'
#' `varcomp()` estimates design-based variance components from a
#' `tbl_sample`: the relvariances between and within clusters, the measure
#' of homogeneity `icc` and the variance ratio. The result is used to plan
#' the next round with [svyplan::n_cluster()]. The estimation inputs are
#' read from the design columns of the sample, and the computation is done
#' by [svyplan::varcomp()].
#'
#' @details
#' The components are weighted by the stage weights below stage 1, never by
#' the overall `.weight`, whose stage-1 factor would overstate every cluster
#' size. With one clustered stage, the weight is the product of the stage
#' weights below stage 1. With two clustered stages, the weight of the
#' second clustered stage and the weight of the element stage (1 when every
#' element is selected) are passed as two vectors, which the correction of
#' [svyplan::varcomp()] for the element stage uses separately.
#'
#' For a first stage with unequal probabilities, the first-stage shares of
#' the PSUs are computed from the stage-1 weights and normalized to sum to 1
#' over the sampled PSUs, within each stratum when the first stage is
#' stratified. For a first stage with equal probabilities, the components of
#' simple random sampling are used. See the Details of
#' [svyplan::varcomp()].
#'
#' The decomposition covers the clustered stages and the rows of the sample
#' as elements. One clustered stage gives components of two stages, and two
#' clustered stages give components of three stages. A sample with more
#' clustered stages is an error, and the deeper stages can be summarized in
#' a design effect. At a stage drawn with replacement or by minimum
#' replacement, each selection is a separate unit, identified by the
#' `.draw_k` column as in [as_svydesign()], so a cluster selected twice
#' enters the decomposition twice.
#'
#' A sample of a second phase, a sample whose reserve is not finalized, a
#' sample with units recorded as not fielded, a sample with shared weights
#' and a sample with certainty PSUs at the first stage are errors. A certainty PSU contributes no
#' variance between PSUs. To estimate the components from the PSUs selected
#' outside certainty, or from part of the sample, pass their rows to
#' [svyplan::varcomp()] with the first-stage shares in `prob` and, when
#' elements were subsampled within PSUs, the weights described above in
#' `weights`.
#'
#' Use this method on the `tbl_sample`, not on the result of
#' [as_svydesign()]. The exported design contains the overall weight, and
#' it records the stage probabilities in its finite population corrections,
#' from which the stage weights are not recovered.
#'
#' @param x A `tbl_sample` with at least one executed clustered stage.
#' @param ... The outcome as a one-sided formula, as in `varcomp(x, ~y)`,
#'   as for the `survey.design` method. The expression is evaluated on the
#'   sample, so `~log(y)` analyzes the log of `y`, and every variable it
#'   names must be a column of the sample. No other argument is accepted
#'   in `...`, and `strata` must be given by its exact name.
#' @param strata Optional one-sided formula over columns of the sample,
#'   such as `~region` or `~interaction(region, urban_rural)`, by which to
#'   estimate components per stratum when the first stage is not
#'   stratified. When the first stage is stratified, the components are
#'   estimated by design stratum, and giving `strata` is an error. Each
#'   stratum must hold whole first-stage clusters. Each stratum, or the
#'   whole sample without strata, requires two first-stage clusters, since
#'   one cluster gives no variance between clusters.
#' @param estimator The estimator the components describe, passed to
#'   [svyplan::varcomp()]: `"expansion"` (default) for an estimated total,
#'   or `"ratio"` for a mean or a proportion, an estimated total over an
#'   estimated number of units. The two differ only when PSU sizes vary and
#'   PSUs are not drawn proportional to size.
#'
#' @return A `svyplan_varcomp` object. Pass it as `icc` to
#'   [svyplan::n_cluster()]. [as.data.frame()] returns the one-row table of
#'   components without strata, or the table of components by stratum. Its
#'   `$diagnostics` table states whether the sample identifies each
#'   component between clusters, and svyplan gives a warning when it does
#'   not. See the Details of [svyplan::varcomp()].
#'
#' @examples
#' ## Two-stage sample
#' # 12 of 24 clusters by PPS on their number of persons, then 4 persons
#' # per cluster
#' set.seed(7)
#' m <- rep(c(4, 6, 8, 10), 6)
#' frame <- data.frame(
#'   cl = rep(sprintf("c%02d", 1:24), m),
#'   size = rep(m, m),
#'   y = 50 + 10 * (rnorm(sum(m)) + rep(rnorm(24, sd = 0.5), m))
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
#' ## Components used to plan the clusters of the next round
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
