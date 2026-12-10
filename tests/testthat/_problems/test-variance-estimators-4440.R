# Extracted from test-variance-estimators.R:4440

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
ve_check <- function(
  label,
  design,
  frame,
  seeds = 1:2,
  report = variance_estimators(design, frame)
) {
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  for (seed in seeds) {
    sample <- suppressMessages(
      suppressWarnings(
        execute(design, frame, seed = seed),
        classes = "samplyr_warning_empty_parent"
      ),
      classes = c(
        "samplyr_message_certainty_selected",
        "samplyr_message_singleton_pool"
      )
    )
    for (i in seq_along(keys)) {
      row <- report[i, ]
      if (row$status == "not applicable" || keys[i] == "random_groups") {
        next
      }
      outcome <- ve_outcome(keys[i], sample, frame)
      why <- ve_disagreement(row, outcome)
      if (!is_null(why)) {
        problems <- c(
          problems,
          paste0(label, " seed ", seed, " ", keys[i], ": ", why)
        )
      }
    }
  }
  problems
}
ve_sample_cases <- function() {
  strata <- function(st, vg = NULL, y = seq_along(st)) {
    f <- data.frame(id = seq_along(st), st = st, y = y)
    if (!is_null(vg)) {
      f$vg <- vg
    }
    f
  }
  psus <- data.frame(
    h = rep(c("A", "B"), c(4, 16)),
    psu = rep(1:6, c(2, 2, 4, 4, 4, 4)),
    y = 1:20
  )
  later <- expand.grid(k = 1:3, sst = 1:4, ea = 1:6)
  later$region <- ifelse(later$ea <= 3, "n", "s")
  later$pair <- (later$sst + 1) %/% 2
  later$y <- seq_len(nrow(later)) %% 9
  list(
    odd_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 3)), c(rep("p", 8), NA, NA, NA))
    ),
    even_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 2)),
      strata(rep(c("A", "B", "C"), c(4, 4, 2)), c(rep("p", 8), "x", "q"))
    ),
    pooled_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = 1),
      strata(rep(c("A", "B"), each = 4), "p")
    ),
    odd_take = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 2, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 6)))
    ),
    lone_stratum = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 1)),
      strata(rep(c("A", "B"), each = 4))
    ),
    srs_ten = list(
      sampling_design() |> draw(n = 10),
      strata(rep("A", 100))
    ),
    certain_psu_one_below = list(
      sampling_design() |>
        stratify_by(h) |>
        cluster_by(psu) |>
        draw(n = c(A = 2, B = 2)) |>
        add_stage() |>
        draw(frac = 0.5),
      psus
    ),
    later_declared = list(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    ),
    later_stratified = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 3) |>
        add_stage() |>
        stratify_by(sst) |>
        draw(n = 1),
      later
    ),
    later_declared_census = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(frac = 1) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    ),
    # Partial samples: the exports read the stages drawn so far.
    partial_before_bernoulli = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 3) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1L
    ),
    partial_before_declared = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 4) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later,
      stages = 1L
    ),
    partial_census_first = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 6) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1L
    ),
    partial_two_of_three = list(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        cluster_by(sst) |>
        draw(n = 2) |>
        add_stage() |>
        draw(frac = 0.5, method = "bernoulli"),
      later,
      stages = 1:2
    )
  )
}
ve_sweep_cases <- function() {
  grid <- lapply(ve_designs(), function(d) list(d, ve_frame()))
  c(grid, ve_sample_cases())
}
ve_sample_sweep <- function(
  cases = ve_sweep_cases(),
  levels = c("none", "summary", "full")
) {
  quiet <- function(expr) {
    suppressMessages(expr, classes = "samplyr_message_singleton_pool")
  }
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  rows <- list()
  for (label in names(cases)) {
    design <- cases[[label]][[1]]
    frame <- cases[[label]][[2]]
    stages <- cases[[label]][["stages"]]
    for (level in levels) {
      sample <- quiet(execute(
        design,
        frame,
        stages = stages,
        seed = 1,
        frame_digest = level
      ))
      reports <- list(
        sample = quiet(variance_estimators(sample)),
        sample_frame = quiet(variance_estimators(sample, frame))
      )
      for (i in seq_along(keys)) {
        if (keys[i] %in% c("joint", "random_groups")) {
          next
        }
        outcome <- NULL
        for (route in names(reports)) {
          row <- reports[[route]][i, ]
          if (row$status == "not applicable") {
            next
          }
          outcome <- outcome %||% ve_outcome(keys[i], sample, frame)
          why <- ve_disagreement(row, outcome)
          rows[[length(rows) + 1L]] <- data.frame(
            case = label,
            level = level,
            route = route,
            key = keys[i],
            status = row$status,
            class = row$class,
            decided_by = row$decided_by,
            risk = paste(ve_allowed(row), collapse = " "),
            risk_text = row$sample_risk,
            export_error = outcome$error,
            export_warnings = paste(outcome$warnings, collapse = " "),
            disagreement = why %||% NA_character_
          )
        }
      }
    }
  }
  do.call(rbind, rows)
}
ve_check_twophase <- function(label, design1, design2, frame, seeds = 1:2) {
  phase1 <- suppressMessages(
    execute(design1, frame, seed = 11),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_singleton_pool"
    )
  )
  report <- variance_estimators(design2, phase1)
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  for (seed in seeds) {
    sample <- suppressMessages(
      execute(design2, phase1, seed = seed),
      classes = "samplyr_message_singleton_pool"
    )
    # A subsample within phase 1's final pools exports as phase 1's design.
    composed <- samplyr:::composed_subsample(sample)
    for (i in seq_along(keys)) {
      if (keys[i] == "random_groups" || report$status[i] == "not applicable") {
        next
      }
      # Its stage-1 matrix is the phase-1 sample's.
      outcome <- if (is.null(composed)) {
        ve_outcome(keys[i], sample, NULL, twophase = TRUE)
      } else {
        ve_outcome(keys[i], sample, frame, joint_source = phase1)
      }
      why <- ve_disagreement(report[i, ], outcome)
      if (!is_null(why)) {
        problems <- c(
          problems,
          paste0(label, " seed ", seed, " ", keys[i], ": ", why)
        )
      }
    }
  }
  problems
}
ve_certain_frame <- function() {
  data.frame(id = 1:30, mos = rep(1, 30), y = (1:30)^2)
}
ve_certain_design <- function(method, n = 30) {
  sampling_design() |>
    draw(
      n = n,
      method = method,
      mos = mos,
      certainty_size = 1,
      certainty_overflow = if (n < 30) "allow" else "error"
    )
}
ve_export <- function(expr) {
  warned <- character(0)
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warned <<- c(warned, class(w)[1])
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warned = warned)
}

# test -------------------------------------------------------------------------
shapes <- list(
    one = function(m, by_size) {
      sampling_design() |>
        stratify_by(region) |>
        draw(n = 2, method = m, mos = if (by_size) households)
    },
    two = function(m, by_size) {
      sampling_design() |>
        add_stage() |>
        stratify_by(region) |>
        cluster_by(ea_id) |>
        draw(n = 2, method = m, mos = if (by_size) households) |>
        add_stage() |>
        draw(n = 4)
    },
    low = function(m, by_size) {
      sampling_design() |>
        add_stage() |>
        cluster_by(ea_id) |>
        draw(n = 4) |>
        add_stage() |>
        draw(n = 2, method = m, mos = if (by_size) households)
    }
  )
checked <- character(0)
for (m in builtin_methods) {
    by_size <- grepl("pps|cube|balanced|sps", m)
    for (shape in names(shapes)) {
      design <- tryCatch(shapes[[shape]](m, by_size), error = function(e) NULL)
      if (is.null(design)) {
        next
      }
      report <- variance_estimators(design)
      expect_false(any(report$decided_by == "frame"), label = paste(m, shape))
      checked <- c(checked, paste(m, shape))
    }
  }
expect_true(all(
    c("systematic one", "pps_systematic two", "pps_systematic_mr low") %in%
      checked
  ))
expect_gte(length(checked), 40L)
