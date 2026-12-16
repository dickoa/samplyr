#' Compare two sampling designs on one frame
#'
#' @description
#' `compare_designs()` resolves two designs on the same register, without
#' selecting any unit, and reports where they agree and where they differ.
#' At the allocation level, it compares the sampling units, the pools and
#' the sample sizes of each stage, and the expected size of each pool. At
#' the expectation level, it compares the first-order inclusion probability
#' of every unit, or its expected number of hits when a design can select a
#' unit more than once.
#'
#' The allocation level compares the sizes resolved from each design, so
#' the method and the measure of size enter it only through those sizes. A
#' method of random size, such as `pps_poisson`, and a measure of size that
#' caps probabilities can change the expected size of a pool and make the
#' allocations differ. A design written with the default `srswor` can
#' therefore state a requirement of a protocol, such as five districts in
#' every region, and be compared with a design that selects a fixed number
#' of districts with probability proportional to size. The expectation level
#' compares the first-order values of the two designs.
#'
#' At both levels, `specification` lists the method and the measure of size
#' of each stage of the two designs, and the printed result lists those that
#' differ under "Outside the verdict". Two designs can have the same
#' probabilities with different methods, and a requirement written with the
#' default method always has a method different from the design that meets
#' it, so these rows do not enter the verdict.
#'
#' The list also contains a control sort, balancing variables, spatial
#' coordinates and permanent random numbers when either design sets them.
#' They do not change the first-order probabilities, so neither level
#' detects them, although a sort changes the possible samples and how the
#' sample is spread. The printed row of a sort shows when the method of the
#' stage does not spread the sample over the sorted variables.
#'
#' @param x,y Two `sampling_design` objects whose stages all end with
#'   [draw()], such as a design restored with [read_design()]. An executed
#'   sample is rejected.
#' @param frame The register on which both designs are resolved, a data
#'   frame.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param key The column of `frame` that identifies the population unit,
#'   bare or as `.data[[v]]`, or several columns with `c()` that identify it
#'   together, such as `c(region, ea_id)`. Required at the expectation
#'   level, where it is a column of the unit table, and optional at the
#'   allocation level, where pools are matched by their rows. It must
#'   identify each row once, have no missing values, and not have the name
#'   of a column added to the unit table (`expectation_x`, `expectation_y`,
#'   `abs_diff`, `rel_diff`, `agree`).
#' @param level The comparison: `"allocation"`, the default, or
#'   `"expectations"`.
#' @param atol,rtol Absolute and relative tolerances. Two values `a` and `b`
#'   agree when `abs(a - b) <= atol + rtol * max(abs(a), abs(b))`. They
#'   apply to the expected pool sizes and to the values compared at the
#'   expectation level. The requested sample sizes are compared exactly.
#' @param allow_approximate Passed to [exante_expectation()] at the
#'   expectation level. Both designs must then have the same probability
#'   tier.
#'
#' @return An object of class `samplyr_design_comparison`, a list with
#'   these elements.
#'
#'   \describe{
#'     \item{`verdict`}{`"differ"` when a check differs, `"unresolved"` when
#'       no check differs and one could not run, and `"agree"` otherwise.}
#'     \item{`level`}{The level compared.}
#'     \item{`expectation_quality`}{At the expectation level, the tier of both
#'       designs, `"exact"` or `"approximate"`, and `NA` otherwise. With
#'       `"approximate"`, the values compared are the targets of the methods,
#'       which the methods reach only approximately, and the printed result
#'       states it.}
#'     \item{`expectation_kind`}{At the expectation level, a character vector
#'       named `x` and `y` with the kind of each design,
#'       `"inclusion_probability"` or `"expected_hits"`, as in
#'       [exante_expectation()], and `NA` otherwise. It does not enter the
#'       verdict.}
#'     \item{`checks`}{A tibble with one row per check: `stage`, `NA` for a
#'       check of the whole design, `check`, `status` (`"agree"`, `"differ"`,
#'       `"unresolved"` or `"not_run"`), `x`, `y` and `detail`. `x` and `y`
#'       give the number of units or pools of each design, or its sample size:
#'       the total at the first stage, and the range over pools at a later
#'       stage, which is `NA` for a random size. They are `NA` for a check
#'       that did not run and at the expectation level.}
#'     \item{`pools`}{At the allocation level, one row per pool of both
#'       designs, with `stage`, `pool_key`, `N`, `n_target_x`, `n_target_y`,
#'       `n_expected_x`, `n_expected_y` and `agree`.}
#'     \item{`units`}{At the expectation level, one row per row of the
#'       register, with the key columns, `expectation_x`, `expectation_y`,
#'       `abs_diff`, `rel_diff` and `agree`.}
#'     \item{`specification`}{Two rows per stage of both designs, with
#'       `stage`, `aspect` (`"method"` or `"mos"`), `x`, `y` and `status`,
#'       and one more row for each of `reserve`, `control`, `aux`, `spread`
#'       and `prn` set in [draw()] by either design, and for
#'       `variance_strata` set in [stratify_by()]. `x` and `y` give the
#'       setting as written, such as `"serp(region, province)"` or
#'       `"c(income, bound(region))"`, and `NA` when it is not set. The status
#'       is `"same"`, `"differ"`, or, for two measures of size in different
#'       columns, `"proportional"` when one is a constant multiple of the
#'       other on every row of `frame`. It does not enter the verdict.}
#'   }
#'
#' @details
#' # Allocation
#'
#' Pools are matched by their rows of the frame, not by the names of the
#' stratification variables. `stratify_by(province, urban_rural)` and
#' `stratify_by(urban_rural)` under a province parent unit form the same
#' pools, and `cluster_by(region, province)` and `cluster_by(province)`
#' form the same units when the province identifiers are nested in regions.
#' When the units of a stage differ, its pools and sample sizes are not
#' compared. When the pools differ, the check names the pools of `x` that
#' are split or merged in `y`.
#'
#' A pool agrees when it has the same sample size and the same expected
#' size in both designs. A reserve in [draw()] adds units to the list of
#' each pool without changing its sample size, so two designs that differ
#' only by a reserve differ here, and the check reports that the lists differ.
#'
#' Below a stage drawn with replacement or with minimum replacement, a pool
#' is described for one hit of its parent unit: its sample size and its
#' expected size are those of each selection of that parent unit.
#'
#' Both designs are resolved on the pools of the same frame, so a
#' comparison does not detect a category absent from the frame. A province
#' without urban EAs forms one pool in both designs, and they agree.
#' [execute()] and [validate_frame()] give a message for such a parent unit
#' when the requirement names its strata in a table of sizes in `n`.
#'
#' # Expectations
#'
#' Each design is resolved with [exante_expectation()], and the two values
#' of every unit are compared. A unit with a value of zero in one design and
#' a positive value in the other can be selected by one design only. The
#' check `coverage` reports such units for any tolerance, and the check
#' `expectations` applies the tolerances to the other units. With
#' approximate expectations, the check is named `target_coverage`, because
#' it compares the targets of the methods. A relative difference is computed
#' only where both values are positive.
#'
#' Agreement means that the first-order values are equal on this frame.
#' Joint inclusion probabilities, variances and the selection algorithm can
#' differ between designs that agree.
#'
#' A design drawn with replacement or with minimum replacement is compared
#' on its expected hits. Such a design and a design without replacement
#' agree when their values agree, because equal values give equal weights.
#' The kind of each design does not enter the verdict. When the two kinds
#' differ, the printed result lists them under "Outside the verdict", as
#' `kind`.
#'
#' # Checks that cannot run
#'
#' A check that cannot run is reported as `"unresolved"`, with the reason,
#' and never as an agreement. This happens for an allocation check between
#' designs with different numbers of stages, methods whose probabilities are
#' unknown, different probability tiers, a stage with `on_capped = "error"`
#' and a pool smaller than its sample size, a pool drawn by size with too
#' few units of positive size, a stage that reuses the permanent random
#' numbers of a stage above, a stage below a reserve, and a register with no
#' units. The expectation check compares the final value of each row, so it
#' runs for any number of stages. A simple random sample of 8 from 80 units
#' agrees with a sample of 4 of 8 EAs of 10 units and 2 units in each,
#' because every unit has probability 0.1 in both.
#'
#' @examples
#' frame <- data.frame(
#'   region = rep(c("North", "South", "East"), each = 40),
#'   district = rep(sprintf("d%02d", 1:12), each = 10),
#'   size = rep(c(5, 9, 4, 7, 6, 8, 3, 9, 5, 6, 7, 4), each = 10),
#'   household = 1:120
#' )
#'
#' ## A requirement and a design that meets it
#' # The protocol requires two districts in every region. A design with the
#' # default method states this requirement.
#' requirement <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(district) |>
#'   draw(n = 2)
#'
#' # The design selects the districts with PPS.
#' written <- sampling_design() |>
#'   stratify_by(region) |>
#'   cluster_by(district) |>
#'   draw(n = 2, method = "pps_brewer", mos = size)
#' compare_designs(requirement, written, frame, key = household)
#'
#' ## A design that does not meet the requirement
#' # Four districts allocated equally over three regions.
#' shared <- sampling_design() |>
#'   stratify_by(region, alloc = "equal") |>
#'   cluster_by(district) |>
#'   draw(n = 4, method = "pps_brewer", mos = size)
#' compare_designs(requirement, shared, frame, key = household)
#'
#' ## A design and its file give the same inclusion probabilities
#' path <- tempfile(fileext = ".json")
#' write_design(written, path)
#' compare_designs(
#'   written, read_design(path), frame,
#'   key = household, level = "expectations"
#' )
#' unlink(path)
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
              "i" = "An executed sample contains one realization. Compare
                     its design with {.code get_design(sample)}."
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
  # Pools are matched by the rows they contain, so a key is required for
  # units only.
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
      # These leave the first-order probabilities unchanged, so neither level
      # detects them. Each is shown when it is set at either stage.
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

#' Error classes that make a comparison unresolved rather than failed
#'
#' Each indicates that the design cannot be resolved on this frame. Any other
#' error, an invalid key or frame for instance, stops the comparison.
#' @noRd
comparison_unresolved_classes <- c(
  "samplyr_error_exante_unsupported",
  "samplyr_error_exante_approximate",
  "samplyr_error_size_capped",
  "samplyr_error_stage_parent_id",
  "samplyr_error_prn_shared",
  "samplyr_error_mos_zero_sum",
  "samplyr_error_mos_too_few_positive",
  "samplyr_error_reserve_unsettled",
  "samplyr_error_certainty_zero_probability",
  "samplyr_error_alloc_min_infeasible",
  "samplyr_error_alloc_max_infeasible",
  "samplyr_error_chance_rounding"
)

#' Run a resolution, turning a documented error into its reason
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
              "The stage has %d units in x and %d in y, formed from different rows.",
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
            "The stage has %s in x and %d in y.",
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
          " The sample sizes agree, but the %s %s units in x and %s in y.",
          if (reserve) "lists have" else "expected sizes are",
          format(round(sum(expected_x), 2), big.mark = ","),
          format(round(sum(expected_y), 2), big.mark = ",")
        )
      } else if (reserve) {
        " The sample sizes agree, but the lists differ."
      } else {
        " The sample sizes agree, but the expected sizes differ."
      }
    } else {
      ""
    }
    # Takes at a later stage are per candidate parent, so no total is exact.
    totals <- if (k == 1L) {
      sprintf(
        " The sample sizes are %s units in x and %s in y.",
        format(sum(target_x), big.mark = ","),
        format(sum(target_y), big.mark = ",")
      )
    } else {
      ""
    }
    # The sample size of the stage: its total at stage 1, per pool afterwards.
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
          paste0("Every pool has the same sample size.", totals)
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
    abort_internal(
      "Internal error: the two designs resolved different registers."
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
#' Zero against a positive value is a coverage difference, determined exactly
#' and counted separately from the tolerance, which applies to the other
#' units.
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
    return(sprintf("The pool of %s is split in %s.", of, by))
  }
  sprintf("Split in %s: %s.", by, format_label_sample(labels))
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
