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
    # 64-bit ids are compared on their bits, since two bit patterns read as NaN.
    # Missing ids are compared apart, so an unconvertible id never matches one.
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

#' The arguments a certainty plan's take stage refuses
#'
#' Shared by [draw()] and the design-file reader, which can hold a take stage
#' the builders never made.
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

  invisible(NULL)
}

#' Refuse a decoded take stage that [draw()] would refuse
#'
#' A plan selects the PSUs at stage 1 and gives the take of a later stage, so
#' a role at the other place is refused too.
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
        "i" = "A plan selects the PSUs at stage 1 ({.val select}) and gives
               the take of a later stage ({.val take})."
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
        "Stage {i}: a certainty plan's take stage needs the same plan at a
         bridged stage 1."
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
#'   ambiguous. Each stratum, or the whole sample without strata, needs two
#'   first-stage clusters, since one cluster has no between-cluster
#'   variance.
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
#' # Two-stage sample: 12 of 24 clusters by PPS on their number of
#' # persons, then 4 persons per cluster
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
