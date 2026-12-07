#' Compare two sampling designs on one frame
#'
#' Resolves both designs on the same register, without drawing, and reports
#' where they agree and where they part. The allocation level matches the
#' sampling units, pools and takes of the two designs at every stage, and
#' reports differences in expected pool size. The expectation level asks
#' whether they give every unit the same first-order inclusion probability,
#' or the same expected number of hits when a design can select a unit more
#' than once.
#'
#' The allocation level ignores the selection method and the measure of
#' size. A design written with the default `srswor` can therefore stand for a
#' requirement of a protocol, such as five districts in every region, and be
#' compared with a design that draws the districts with probability
#' proportional to size. The expectation level compares the designs as they
#' would select.
#'
#' At either level, the method and the measure of size of each stage are
#' set side by side in `specification`, outside the verdict, and the print
#' lists those that differ under `Outside the verdict`. Two designs can
#' agree on their probabilities with different methods, and a requirement
#' written with the default method differs from the design that meets it by
#' construction, so the list describes the two specifications without
#' judging them.
#'
#' The list also holds a control sort, balancing variables, spatial
#' coordinates and permanent random numbers when either design sets them.
#' They leave the first-order probabilities unchanged, so neither level can
#' see them, although a sort changes which samples are possible and how the
#' sample spreads. The printed row for a sort says when the method of the
#' stage does not spread the sample over the sorted variables.
#'
#' @param x,y Two `sampling_design` objects, each with a complete [draw()] on
#'   every stage. A design restored with [read_design()] is one. An executed
#'   sample is refused.
#' @param frame The register both designs are resolved on, a data frame.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param key The column of `frame` identifying the population unit, bare
#'   or as `.data[[v]]`, or several with `c()` that together identify it,
#'   such as `c(region, ea_id)`. Needed at the expectation level, where the unit
#'   table carries it, and optional at the allocation level, which matches
#'   pools by the rows they hold. Given, it must identify each row once,
#'   have no missing values, and not share a name with a column the unit
#'   table adds (`expectation_x`, `expectation_y`, `abs_diff`, `rel_diff`,
#'   `agree`).
#' @param level What to compare, `"allocation"` (default) or
#'   `"expectations"`.
#' @param atol,rtol Absolute and relative tolerances. Two values `a` and `b`
#'   agree when `abs(a - b) <= atol + rtol * max(abs(a), abs(b))`. They
#'   apply to expected pool sizes and to the values of the expectation
#'   level. Requested takes are compared exactly.
#' @param allow_approximate Passed to [exante_expectation()] at the
#'   expectation level. Both designs must then have the same probability
#'   tier.
#'
#' @return An object of class `samplyr_design_comparison`, a list with
#'   - `verdict`: `"agree"`, `"differ"` or `"unresolved"`.
#'   - `level`: the level compared.
#'   - `expectation_quality`: at the expectation level, the tier both
#'     designs share, `"exact"` or `"approximate"`, and `NA` otherwise. With
#'     `"approximate"`, what agrees is the targets of the methods, which they
#'     meet only to an approximation, and the print says so.
#'   - `expectation_kind`: at the expectation level, a character vector
#'     named `x` and `y` with each design's kind, `"inclusion_probability"`
#'     or `"expected_hits"` (see [exante_expectation()]), and `NA` for both
#'     otherwise. It does not enter the verdict.
#'   - `checks`: a tibble with one row per check, with `stage` (`NA` for a
#'     check of the whole design), `check`, `status` (`"agree"`, `"differ"`,
#'     `"unresolved"` or `"not_run"`), `x` and `y` and `detail`. `x` and `y`
#'     hold each design's count of units or pools, or its take: the total at
#'     the first stage and the range per pool at a later one, which is `NA`
#'     for a random size. They are `NA` for a check that did not run and at
#'     the expectation level.
#'   - `pools`: at the allocation level, one row per pool the two designs
#'     share, with `stage`, `pool_key`, `N`, `n_target_x`, `n_target_y`,
#'     `n_expected_x`, `n_expected_y` and `agree`.
#'   - `units`: at the expectation level, one row per register row, with the
#'     key columns, `expectation_x`, `expectation_y`, `abs_diff`, `rel_diff`
#'     and `agree`.
#'   - `specification`: two rows per stage the designs both have, with
#'     `stage`, `aspect` (`"method"` or `"mos"`), `x`, `y` and `status`,
#'     and one more row for each of `reserve`, `control`, `aux`, `spread`
#'     and `prn` that either stage sets in [draw()], and for
#'     `variance_strata` that either sets in [stratify_by()]. `x` and `y` hold the
#'     setting as written, such as `"serp(region, province)"` or
#'     `"c(income, bound(region))"`, and `NA` where it is unset.
#'     The status is `"same"`, `"differ"`, or for two measures of size in
#'     different columns, `"proportional"` when one is a constant multiple
#'     of the other on every row of `frame`. It does not enter the verdict.
#'
#'   The verdict is `"differ"` when any check differs, `"unresolved"` when
#'   none differs but one could not run, and `"agree"` otherwise.
#'
#' @details
#' # Allocation
#'
#' Pools are matched by the frame rows they hold, never by the names of the
#' stratification variables. `stratify_by(province, urban_rural)` and
#' `stratify_by(urban_rural)` under a province parent form the same pools,
#' and `cluster_by(region, province)` and `cluster_by(province)` form the
#' same units when province ids are nested in regions. When the units of a
#' stage differ, its pools and takes are not compared. When the pools
#' differ, the check names the pools of `x` that `y` splits or merges.
#'
#' A pool agrees when both designs give it the same take and the same
#' expected size. A reserve in [draw()] lengthens each pool's list without
#' changing its take, so two designs that differ only by a reserve differ
#' here, and the check says the lists differ.
#'
#' Below a stage drawn with replacement or with minimum replacement, a pool
#' is described for one hit of its parent: its take and its expected size
#' are those of each selection of that parent.
#'
#' Two designs on the same frame see the same pools, so a comparison cannot
#' find a category the frame lacks. A province without urban EAs forms one
#' pool in both designs, and they agree. [execute()] and [validate_frame()]
#' report such a parent with `samplyr_message_absent_strata` when the
#' requirement names its strata in an explicit `n` table.
#'
#' # Expectations
#'
#' Each design is resolved with [exante_expectation()], and the two values
#' of every unit are compared. A unit with a value of zero in one design and
#' a positive one in the other can be drawn by one design only. The check
#' `coverage` reports such units, whatever the tolerances, and the check
#' `expectations` applies the tolerances to the other units. With
#' approximate expectations the check is named `target_coverage`, because
#' it compares the targets of the methods. A relative
#' difference is computed only where both values are positive. A verdict of agreement says that the first-order values agree
#' on this frame. It says nothing about joint inclusion probabilities,
#' variances or the selection algorithm, which can differ between designs
#' that agree.
#'
#' A design drawn with replacement or with minimum replacement is compared
#' on its expected hits. Such a design and one drawn without replacement
#' agree when their values agree, since equal values give equal weights.
#' The kind of each design does not enter the verdict. When the two kinds
#' differ, the print lists them outside the verdict, as `kind`.
#'
#' # What is not compared
#'
#' A check that cannot run is reported as `"unresolved"` with the reason,
#' never as agreement: an allocation check between designs with different
#' numbers of stages, methods whose probabilities are unknown, mixed
#' probability tiers, a stage that sets `on_capped = "error"` on a frame
#' with short pools, a pool drawn by size with too few units of positive
#' size, a stage that reuses the permanent random numbers of a stage above,
#' a stage below a reserve that is not settled, and a register with no
#' units. The expectation check compares each row's final value,
#' so it runs whatever the number of stages. A simple random sample of 8 from 80 agrees with 4 of 8
#' equal EAs and 2 of their 10 units each, since every row has probability
#' 0.1 under both.
#'
#' @examples
#' frame <- data.frame(
#'   region = rep(c("North", "South", "East"), each = 40),
#'   district = rep(sprintf("d%02d", 1:12), each = 10),
#'   size = rep(c(5, 9, 4, 7, 6, 8, 3, 9, 5, 6, 7, 4), each = 10),
#'   household = 1:120
#' )
#'
#' # A protocol asks for two districts in every region. A sketch design
#' # states that requirement in the grammar, with the default method.
#' requirement <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(district) |>
#'   draw(n = 2)
#'
#' # The design as written draws districts with PPS.
#' written <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(district) |>
#'   draw(n = 2, method = "pps_brewer", mos = size)
#' compare_designs(requirement, written, frame, key = household)
#'
#' # A design that shares four districts across the regions departs from it.
#' shared <- sampling_design() |>
#'   stratify_by(region, alloc = "equal") |>
#'   cluster_by(district) |>
#'   draw(n = 4, method = "pps_brewer", mos = size)
#' compare_designs(requirement, shared, frame, key = household)
#'
#' # A design and its own file give the same inclusion probabilities.
#' path <- tempfile(fileext = ".json")
#' write_design(written, path)
#' compare_designs(
#'   written, read_design(path), frame,
#'   key = household, level = "expectations"
#' )
#' unlink(path)
#'
#' @references
#' Hansen, M. H. and Hurwitz, W. N. (1943). On the theory of sampling from
#' finite populations. *Annals of Mathematical Statistics*, 14(4), 333-362.
#' \doi{10.1214/aoms/1177731356}
#'
#' \enc{Särndal}{Sarndal}, C.-E., Swensson, B. and Wretman, J. (1992).
#' *Model Assisted Survey Sampling*. Springer.
#'
#' @seealso [exante_expectation()] for the values of one design,
#'   [frame_summary()] for the pools of one design
#' @family diagnostics
#' @export
compare_designs <- function(
  x,
  y,
  frame,
  ...,
  key,
  level = c("allocation", "expectations"),
  atol = sqrt(.Machine$double.eps),
  rtol = 0,
  allow_approximate = FALSE
) {
  check_keyword_args(
    enquos(...),
    c("key", "level", "atol", "rtol", "allow_approximate")
  )
  call <- current_env()
  for (arg in c("x", "y")) {
    if (!is_sampling_design(get(arg))) {
      abort_samplyr(
        c(
          "{.arg {arg}} must be a {.cls sampling_design}.",
          if (is_tbl_sample(get(arg))) {
            c(
              "i" = "Compare designs before execution. An executed sample
                     carries one realization, not the design alone."
            )
          }
        ),
        class = "samplyr_error_compare_argument"
      )
    }
  }
  level <- with_error_class(
    rlang::arg_match(level),
    "samplyr_error_compare_argument"
  )
  for (arg in c("atol", "rtol")) {
    value <- get(arg)
    if (
      !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value) ||
        value < 0
    ) {
      abort_samplyr(
        "{.arg {arg}} must be one finite number, zero or more.",
        class = "samplyr_error_compare_argument"
      )
    }
  }
  check_exante_approximate_arg(allow_approximate, call = call)
  check_exante_design_complete(x, call = call)
  check_exante_design_complete(y, call = call)
  # Pools are matched by the rows they hold, so only units need a key.
  key_quo <- rlang::enquo(key)
  key_col <- if (
    identical(level, "allocation") &&
      rlang::quo_is_missing(key_quo)
  ) {
    NULL
  } else {
    parse_frame_key(
      key_quo,
      class = "samplyr_error_exante_key",
      why = c(
        "i" = "At {.code level = \"expectations\"} it identifies each
               unit of {.arg frame}, so that the two designs' expectations
               are matched unit by unit.",
        "i" = "Use a bare column of {.arg frame} with one value per row, or
               {.code c()} of columns that together name each row."
      )
    )
  }
  generated <- c(
    "expectation_x",
    "expectation_y",
    "abs_diff",
    "rel_diff",
    "agree"
  )
  taken <- intersect(key_col, generated)
  if (length(taken) > 0L) {
    abort_samplyr(
      c(
        "{.arg key} must not be named {.field {taken}}.",
        "i" = "The unit table adds the columns {.field {generated}}.
               Rename the key column in {.arg frame}."
      ),
      class = "samplyr_error_exante_key"
    )
  }

  result <- if (identical(level, "allocation")) {
    compare_allocations(x, y, frame, key_col, atol, rtol, call = call)
  } else {
    compare_expectations(
      x,
      y,
      frame,
      key_col,
      atol,
      rtol,
      allow_approximate,
      call = call
    )
  }
  new_design_comparison(
    level,
    result$checks,
    result$pools,
    result$units,
    expectation_quality = result$expectation_quality %||% NA_character_,
    expectation_kind = if (identical(level, "expectations")) {
      c(x = design_expectation_kind(x), y = design_expectation_kind(y))
    } else {
      c(x = NA_character_, y = NA_character_)
    },
    specification = compare_specifications(x, y, frame)
  )
}

#' The method and measure of size of each stage, side by side
#'
#' A description outside the verdict. Measures of size in different columns
#' are proportional when one is a constant multiple of the other on every
#' row of the frame, which gives the same probabilities.
#' @noRd
compare_specifications <- function(x, y, frame) {
  rows <- lapply(
    seq_len(min(length(x$stages), length(y$stages))),
    function(k) {
      dx <- x$stages[[k]]$draw_spec
      dy <- y$stages[[k]]$draw_spec
      mos_x <- dx$mos %||% NA_character_
      mos_y <- dy$mos %||% NA_character_
      mos_status <- if (identical(mos_x, mos_y)) {
        "same"
      } else if (
        !anyNA(c(mos_x, mos_y)) &&
          proportional_columns(frame, mos_x, mos_y)
      ) {
        "proportional"
      } else {
        "differ"
      }
      out <- tibble::tibble(
        stage = k,
        aspect = c("method", "mos"),
        x = c(dx$method, mos_x),
        y = c(dy$method, mos_y),
        status = c(
          if (identical(dx$method, dy$method)) "same" else "differ",
          mos_status
        )
      )
      # These leave the first-order probabilities unchanged, so neither
      # level can see them. Each shows whenever either stage sets it.
      for (aspect in c("reserve", "control", "aux", "spread", "prn")) {
        value_x <- format_spec_aspect(dx, aspect)
        value_y <- format_spec_aspect(dy, aspect)
        if (is.na(value_x) && is.na(value_y)) {
          next
        }
        out <- tibble::add_row(
          out,
          stage = k,
          aspect = aspect,
          x = value_x,
          y = value_y,
          status = if (identical(value_x, value_y)) "same" else "differ"
        )
      }
      # Variance strata change the variance only.
      vx <- format_variance_strata(x$stages[[k]]$strata)
      vy <- format_variance_strata(y$stages[[k]]$strata)
      if (!is.na(vx) || !is.na(vy)) {
        out <- tibble::add_row(
          out,
          stage = k,
          aspect = "variance_strata",
          x = vx,
          y = vy,
          status = if (identical(vx, vy)) "same" else "differ"
        )
      }
      out
    }
  )
  if (length(rows) == 0L) {
    return(tibble::tibble(
      stage = integer(),
      aspect = character(),
      x = character(),
      y = character(),
      status = character()
    ))
  }
  do.call(rbind, rows)
}

#' The variance strata of a stage as written, `NA` when it declares none
#' @noRd
format_variance_strata <- function(strata) {
  cols <- strata$variance_strata
  if (length(cols) == 0L) {
    NA_character_
  } else if (length(cols) == 1L) {
    cols
  } else {
    paste0("c(", paste(cols, collapse = ", "), ")")
  }
}

#' One aspect of a draw specification as written, `NA` when it is unset
#' @noRd
format_spec_aspect <- function(spec, aspect) {
  as_written <- function(terms) {
    if (length(terms) == 0L) {
      NA_character_
    } else if (length(terms) == 1L) {
      terms
    } else {
      paste0("c(", paste(terms, collapse = ", "), ")")
    }
  }
  switch(
    aspect,
    reserve = if (is_null(spec$reserve)) {
      NA_character_
    } else {
      as.character(spec$reserve)
    },
    control = format_control_quos(spec$control) %||% NA_character_,
    aux = as_written(c(
      spec$aux,
      if (!is_null(spec$bounds)) paste0("bound(", spec$bounds, ")")
    )),
    spread = as_written(spec$spread),
    prn = as_written(spec$prn)
  )
}

#' Is one numeric column a constant multiple of another on every row?
#' @noRd
proportional_columns <- function(frame, a, b) {
  if (!all(c(a, b) %in% names(frame))) {
    return(FALSE)
  }
  u <- frame[[a]]
  v <- frame[[b]]
  if (
    !is.numeric(u) ||
      !is.numeric(v) ||
      !all(is.finite(u)) ||
      !all(is.finite(v)) ||
      max(abs(u)) == 0 ||
      max(abs(v)) == 0
  ) {
    return(FALSE)
  }
  # A size of zero against a positive one is a unit only one design can draw.
  if (any((u > 0) != (v > 0))) {
    return(FALSE)
  }
  # Scaled first, so that the sums of large sizes cannot overflow.
  u <- u / max(abs(u))
  v <- v / max(abs(v))
  if (sum(v) <= 0) {
    return(FALSE)
  }
  scale <- sum(u) / sum(v)
  tol <- sqrt(.Machine$double.eps)
  all(within_tolerance(u, scale * v, tol * max(abs(u)), tol))
}

#' Refusals that make a comparison unresolved rather than fail
#'
#' Each says the design cannot be resolved on this frame. Anything else, an
#' invalid key or frame for instance, stops the comparison.
#' @noRd
comparison_unresolved_classes <- c(
  "samplyr_error_exante_unsupported",
  "samplyr_error_exante_approximate",
  "samplyr_error_size_capped",
  "samplyr_error_stage_parent_id",
  "samplyr_error_prn_shared",
  "samplyr_error_mos_zero_sum",
  "samplyr_error_mos_positive_short",
  "samplyr_error_reserve_unsettled",
  "samplyr_error_certainty_zero_probability",
  "samplyr_error_alloc_min_infeasible",
  "samplyr_error_alloc_max_infeasible",
  "samplyr_error_chance_rounding"
)

#' Run a resolution, turning a documented refusal into its reason
#' @noRd
try_resolve <- function(expr) {
  tryCatch(
    list(value = expr, reason = NULL),
    error = function(e) {
      if (!rlang::inherits_any(e, comparison_unresolved_classes)) {
        stop(e)
      }
      # A header wrapped in the source keeps its line breaks.
      reason <- gsub("\\s+", " ", cli::ansi_strip(rlang::cnd_header(e)))
      list(value = NULL, reason = reason)
    }
  )
}

#' @noRd
comparison_check <- function(
  stage,
  check,
  status,
  detail,
  x = NA_character_,
  y = NA_character_
) {
  tibble::tibble(
    stage = as.integer(stage),
    check = check,
    status = status,
    x = as.character(x),
    y = as.character(y),
    detail = detail
  )
}

#' @noRd
within_tolerance <- function(a, b, atol, rtol) {
  abs(a - b) <= atol + rtol * pmax(abs(a), abs(b))
}

#' The pool and unit of every register row at one stage
#' @noRd
stage_row_partition <- function(resolved, n_rows) {
  pool <- rep(NA_integer_, n_rows)
  unit <- rep(NA_integer_, n_rows)
  offset <- 0L
  for (i in seq_along(resolved$pools)) {
    p <- resolved$pools[[i]]
    pool[p$rows] <- i
    unit[p$rows] <- offset + p$row_units
    offset <- offset + as.integer(p$N)
  }
  list(pool = pool, unit = unit)
}

#' Do two labelings of the same rows group them identically?
#' @noRd
same_partition <- function(a, b) {
  if (!identical(is.na(a), is.na(b))) {
    return(FALSE)
  }
  keep <- !is.na(a)
  a <- a[keep]
  b <- b[keep]
  pairs <- unique(data.frame(a = a, b = b))
  nrow(pairs) == length(unique(a)) && nrow(pairs) == length(unique(b))
}

#' Labels of the pools of one resolved stage
#' @noRd
resolved_pool_labels <- function(walked, stage_idx) {
  resolved <- walked$stages[[stage_idx]]
  first_rows <- vapply(resolved$pools, function(p) p$first_row, integer(1))
  exante_pool_labels(
    walked$design,
    stage_idx,
    walked$frames[[stage_idx]],
    first_rows,
    resolved$strata_vars,
    resolved$ancestor_vars
  )
}

#' Pools of `a` whose rows fall in more than one pool of `b`
#' @noRd
split_pools <- function(a, b, labels) {
  keep <- !is.na(a) & !is.na(b)
  spans <- tapply(b[keep], a[keep], function(v) length(unique(v)))
  ids <- as.integer(names(spans)[spans > 1L])
  labels[ids]
}

#' @noRd
compare_allocations <- function(x, y, frame, key_col, atol, rtol, call) {
  no_pools <- tibble::tibble(
    stage = integer(),
    pool_key = character(),
    N = double(),
    n_target_x = double(),
    n_target_y = double(),
    n_expected_x = double(),
    n_expected_y = double(),
    agree = logical()
  )
  if (length(x$stages) != length(y$stages)) {
    return(list(
      checks = comparison_check(
        NA,
        "stages",
        "unresolved",
        sprintf(
          "x has %d %s and y has %d, so no stage can be matched.",
          length(x$stages),
          plural_suffix(length(x$stages), "stage"),
          length(y$stages)
        ),
        x = length(x$stages),
        y = length(y$stages)
      ),
      pools = no_pools
    ))
  }
  walked_x <- try_resolve(resolve_exante_register(
    x,
    frame,
    key_col,
    call = call
  ))
  walked_y <- try_resolve(resolve_exante_register(
    y,
    frame,
    key_col,
    call = call
  ))
  if (!is_null(walked_x$reason) || !is_null(walked_y$reason)) {
    reasons <- c(
      if (!is_null(walked_x$reason)) paste0("x: ", walked_x$reason),
      if (!is_null(walked_y$reason)) paste0("y: ", walked_y$reason)
    )
    return(list(
      checks = comparison_check(
        NA,
        "stages",
        "unresolved",
        paste(reasons, collapse = " ")
      ),
      pools = no_pools
    ))
  }
  wx <- walked_x$value
  wy <- walked_y$value
  n_rows <- nrow(wx$register)
  if (n_rows == 0L) {
    return(list(
      checks = comparison_check(
        NA,
        "stages",
        "unresolved",
        "The register has no units."
      ),
      pools = no_pools
    ))
  }

  checks <- list()
  pools <- list()
  for (k in seq_along(wx$stages)) {
    rx <- wx$stages[[k]]
    ry <- wy$stages[[k]]
    px <- stage_row_partition(rx, n_rows)
    py <- stage_row_partition(ry, n_rows)
    n_units_x <- length(unique(stats::na.omit(px$unit)))
    n_units_y <- length(unique(stats::na.omit(py$unit)))
    labels_x <- resolved_pool_labels(wx, k)
    labels_y <- resolved_pool_labels(wy, k)

    if (!same_partition(px$unit, py$unit)) {
      checks <- c(
        checks,
        list(
          comparison_check(
            k,
            "units",
            "differ",
            sprintf(
              "x forms %d units and y forms %d, from different rows.",
              n_units_x,
              n_units_y
            ),
            x = fmt_count(n_units_x),
            y = fmt_count(n_units_y)
          ),
          comparison_check(k, "pools", "not_run", "The units differ."),
          comparison_check(k, "targets", "not_run", "The units differ.")
        )
      )
      next
    }
    checks <- c(
      checks,
      list(comparison_check(
        k,
        "units",
        "agree",
        count_text(n_units_x, "unit"),
        x = fmt_count(n_units_x),
        y = fmt_count(n_units_y)
      ))
    )

    if (!same_partition(px$pool, py$pool)) {
      split_by_y <- split_pools(px$pool, py$pool, labels_x)
      split_by_x <- split_pools(py$pool, px$pool, labels_y)
      detail <- paste(
        c(
          sprintf(
            "x forms %s and y forms %d.",
            pool_count(length(rx$pools)),
            length(ry$pools)
          ),
          split_text("y", "x", split_by_y),
          split_text("x", "y", split_by_x)
        ),
        collapse = " "
      )
      checks <- c(
        checks,
        list(
          comparison_check(
            k,
            "pools",
            "differ",
            detail,
            x = fmt_count(length(rx$pools)),
            y = fmt_count(length(ry$pools))
          ),
          comparison_check(k, "targets", "not_run", "The pools differ.")
        )
      )
      next
    }
    checks <- c(
      checks,
      list(comparison_check(
        k,
        "pools",
        "agree",
        count_text(length(rx$pools), "pool"),
        x = fmt_count(length(rx$pools)),
        y = fmt_count(length(ry$pools))
      ))
    )

    first_x <- vapply(rx$pools, function(p) p$rows[[1]], integer(1))
    match_y <- py$pool[first_x]
    target_x <- vapply(rx$pools, function(p) as.double(p$n_target), double(1))
    target_y <- vapply(ry$pools, function(p) as.double(p$n_target), double(1))[
      match_y
    ]
    expected_x <- vapply(rx$pools, function(p) sum(p$chance), double(1))
    expected_y <- vapply(ry$pools, function(p) sum(p$chance), double(1))[
      match_y
    ]
    agree <- (target_x == target_y) %in%
      TRUE &
      within_tolerance(expected_x, expected_y, atol, rtol)
    pools[[k]] <- tibble::tibble(
      stage = k,
      pool_key = labels_x,
      N = vapply(rx$pools, function(p) as.double(p$N), double(1)),
      n_target_x = target_x,
      n_target_y = target_y,
      n_expected_x = expected_x,
      n_expected_y = expected_y,
      agree = agree
    )
    # Equal takes with different expected sizes come from the list, as a
    # reserve adds to it, or from a random size.
    same_take <- (target_x == target_y) %in% TRUE
    listed <- if (any(!agree & same_take)) {
      reserve <- !is_null(x$stages[[k]]$draw_spec$reserve) ||
        !is_null(y$stages[[k]]$draw_spec$reserve)
      if (k == 1L) {
        sprintf(
          " The takes agree, but x %s %s units in all and y %s.",
          if (reserve) "lists" else "expects",
          format(round(sum(expected_x), 2), big.mark = ","),
          format(round(sum(expected_y), 2), big.mark = ",")
        )
      } else if (reserve) {
        " The takes agree, but the lists differ."
      } else {
        " The takes agree, but the expected sizes differ."
      }
    } else {
      ""
    }
    # Takes at a later stage are per candidate parent, so no total is exact.
    totals <- if (k == 1L) {
      sprintf(
        " x takes %s units in all, y %s.",
        format(sum(target_x), big.mark = ","),
        format(sum(target_y), big.mark = ",")
      )
    } else {
      ""
    }
    # The take of the stage: its total at stage 1, per pool afterwards.
    take <- function(v) {
      if (anyNA(v)) {
        NA_character_
      } else if (k == 1L) {
        fmt_count(sum(v))
      } else {
        summary_range(v, fmt_count)
      }
    }
    checks <- c(
      checks,
      list(comparison_check(
        k,
        "targets",
        if (all(agree)) "agree" else "differ",
        x = take(target_x),
        y = take(target_y),
        if (all(agree)) {
          paste0("Every pool takes the same.", totals)
        } else {
          paste0(
            if (length(agree) == 1L) {
              "The pool differs."
            } else {
              sprintf(
                "%d of %d pools differ%s.",
                sum(!agree),
                length(agree),
                label_note(labels_x[!agree])
              )
            },
            if (all(same_take[!agree])) listed else paste0(totals, listed)
          )
        }
      ))
    )
  }
  list(
    checks = do.call(rbind, checks),
    pools = if (length(pools)) do.call(rbind, pools) else no_pools
  )
}

#' @noRd
compare_expectations <- function(
  x,
  y,
  frame,
  key_col,
  atol,
  rtol,
  allow_approximate,
  call
) {
  resolve <- function(design) {
    try_resolve(resolve_exante_expectation(
      design,
      frame,
      key_col,
      allow_approximate = allow_approximate,
      call = call
    ))
  }
  rx <- resolve(x)
  ry <- resolve(y)
  no_units <- tibble::as_tibble(c(
    stats::setNames(rep(list(character()), length(key_col)), key_col),
    list(
      expectation_x = double(),
      expectation_y = double(),
      abs_diff = double(),
      rel_diff = double(),
      agree = logical()
    )
  ))
  if (!is_null(rx$reason) || !is_null(ry$reason)) {
    reasons <- c(
      if (!is_null(rx$reason)) paste0("x: ", rx$reason),
      if (!is_null(ry$reason)) paste0("y: ", ry$reason)
    )
    return(list(
      checks = comparison_check(
        NA,
        "expectations",
        "unresolved",
        paste(reasons, collapse = " ")
      ),
      units = no_units
    ))
  }
  rx <- rx$value
  ry <- ry$value
  if (nrow(rx$keys) == 0L) {
    return(list(
      checks = comparison_check(
        NA,
        "expectations",
        "unresolved",
        "The register has no units."
      ),
      units = no_units
    ))
  }
  if (!identical(rx$expectation_quality, ry$expectation_quality)) {
    return(list(
      checks = comparison_check(
        NA,
        "expectations",
        "unresolved",
        sprintf(
          "x has %s expectations and y %s, which are not compared.",
          rx$expectation_quality,
          ry$expectation_quality
        )
      ),
      units = no_units
    ))
  }
  # Both resolved the same register, so its rows align.
  if (!identical(rx$keys, ry$keys)) {
    abort_samplyr(
      "Internal error: the two designs resolved different registers.",
      call = NULL,
      class = "samplyr_error_internal"
    )
  }

  diff <- expectation_differences(rx$expectation, ry$expectation, atol, rtol)
  quality <- rx$expectation_quality
  units <- rx$keys
  units$expectation_x <- rx$expectation
  units$expectation_y <- ry$expectation
  units$abs_diff <- diff$abs_diff
  units$rel_diff <- diff$rel_diff
  units$agree <- diff$agree
  uncovered <- diff$uncovered
  coverage_detail <- if (!any(uncovered)) {
    "No unit has a positive value in one design only."
  } else {
    sprintf(
      "%s %s with value zero in one design only, %s in x and %s in y%s.",
      format(sum(uncovered), big.mark = ","),
      plural_suffix(sum(uncovered), "unit"),
      format(sum(uncovered & rx$expectation <= 0), big.mark = ","),
      format(sum(uncovered & ry$expectation <= 0), big.mark = ","),
      label_note(key_labels(rx$keys[uncovered, , drop = FALSE], names(rx$keys)))
    )
  }
  list(
    checks = rbind(
      comparison_check(
        NA,
        "expectations",
        if (all(diff$agree | uncovered)) "agree" else "differ",
        diff$detail
      ),
      comparison_check(
        NA,
        if (identical(quality, "approximate")) {
          "target_coverage"
        } else {
          "coverage"
        },
        if (any(uncovered)) "differ" else "agree",
        coverage_detail
      )
    ),
    units = units,
    expectation_quality = quality
  )
}

#' Unit by unit differences between two expectation vectors
#'
#' Zero against a positive value is a coverage difference, decided exactly
#' and counted apart from the tolerance, which applies among the other units.
#' @noRd
expectation_differences <- function(p_x, p_y, atol, rtol) {
  abs_diff <- abs(p_x - p_y)
  positive <- p_x > 0 & p_y > 0
  rel_diff <- ifelse(positive, abs_diff / pmax(p_x, p_y), NA_real_)
  uncovered <- (p_x > 0) != (p_y > 0)
  close <- within_tolerance(p_x, p_y, atol, rtol)
  agree <- close & !uncovered
  compared <- !uncovered
  detail <- paste0(
    sprintf(
      "%s units, %s differ. Largest absolute difference %s",
      format(sum(compared), big.mark = ","),
      format(sum(!close[compared]), big.mark = ","),
      format(max(c(0, abs_diff[compared])), digits = 3)
    ),
    if (any(positive)) {
      sprintf(
        ", largest relative difference %s",
        format(max(rel_diff, na.rm = TRUE), digits = 3)
      )
    },
    "."
  )
  list(
    abs_diff = abs_diff,
    rel_diff = rel_diff,
    agree = agree,
    uncovered = uncovered,
    n_coverage = sum(uncovered),
    detail = detail
  )
}

#' A count and its noun, singular for one
#' @noRd
count_text <- function(n, noun) {
  paste0(format(n, big.mark = ","), " ", plural_suffix(n, noun), ".")
}

#' A count of pools, as plain text
#' @noRd
pool_count <- function(n) {
  paste(format(n, big.mark = ","), plural_suffix(n, "pool"))
}

#' The pools of one design another splits, as plain text
#'
#' A stage with neither strata nor parents forms one pool, which has no
#' label.
#' @noRd
split_text <- function(by, of, labels) {
  if (length(labels) == 0L) {
    return(NULL)
  }
  labels <- labels[!is.na(labels)]
  if (length(labels) == 0L) {
    return(sprintf("%s splits the pool of %s.", by, of))
  }
  sprintf("%s splits %s.", by, format_label_sample(labels))
}

#' The labels of some pools in parentheses, or nothing for unlabeled pools
#' @noRd
label_note <- function(labels) {
  labels <- labels[!is.na(labels)]
  if (length(labels) == 0L) {
    ""
  } else {
    paste0(" (", format_label_sample(labels), ")")
  }
}

#' Name a few labels and count the rest, as plain text
#' @noRd
format_label_sample <- function(labels, max_shown = 3L) {
  shown <- utils::head(labels, max_shown)
  text <- paste0("\"", shown, "\"", collapse = ", ")
  if (length(labels) > max_shown) {
    text <- paste0(text, " and ", length(labels) - max_shown, " more")
  }
  text
}

#' @noRd
new_design_comparison <- function(
  level,
  checks,
  pools = NULL,
  units = NULL,
  expectation_quality = NA_character_,
  expectation_kind = c(x = NA_character_, y = NA_character_),
  specification = NULL
) {
  verdict <- if (any(checks$status == "differ")) {
    "differ"
  } else if (any(checks$status %in% c("unresolved", "not_run"))) {
    "unresolved"
  } else {
    "agree"
  }
  structure(
    list(
      verdict = verdict,
      level = level,
      expectation_quality = expectation_quality,
      expectation_kind = expectation_kind,
      checks = checks,
      pools = pools,
      units = units,
      specification = specification
    ),
    class = "samplyr_design_comparison"
  )
}
