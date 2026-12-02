# Extracted from test-variance-strata.R:452

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
vs_file_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_file_with <- function(strata, stage = 1L) {
  doc <- jsonlite::fromJSON(
    design_json(vs_file_design()),
    simplifyVector = FALSE
  )
  doc$design$stages[[stage]]$strata <- strata
  as.character(jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null"))
}
vs_frame <- function() {
  data.frame(
    id = 1:40,
    region = rep(c("a", "b", "c", "d"), each = 10),
    pair = rep(c(1, 1, 2, 2), each = 10),
    y = 1:40
  )
}
vs_design <- function(n = 1) {
  sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = n)
}
vs_entry_points <- function(design, frame) {
  quiet <- function(expr) suppressMessages(suppressWarnings(expr))
  list(
    execute = function() quiet(execute(design, frame, seed = 1)),
    validate_frame = function() quiet(validate_frame(design, frame)),
    variance_estimators = function() quiet(variance_estimators(design, frame)),
    read_design = function() {
      quiet(execute(read_design(design_json(design)), frame, seed = 1))
    }
  )
}
vs_two_stage <- function(declared = TRUE) {
  design <- sampling_design() |> add_stage()
  design <- if (declared) {
    stratify_by(design, region, variance_strata = pair)
  } else {
    stratify_by(design, region)
  }
  design |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_psu <- function() {
  data.frame(
    ea = 1:8,
    region = rep(c("a", "b", "c", "d"), each = 2),
    pair = rep(c(1, 1, 2, 2), each = 2)
  )
}
vs_hh <- function() {
  data.frame(ea = rep(1:8, each = 5), hh = 1:40, y = 1:40)
}
vs_collapsed_variance <- function(t, group) {
  sum(vapply(
    split(t, group),
    function(v) length(v) / (length(v) - 1) * sum((v - mean(v))^2),
    numeric(1)
  ))
}
vs_frame_y <- function(groups) {
  h <- length(groups)
  data.frame(
    id = seq_len(10 * h),
    region = rep(letters[seq_len(h)], each = 10),
    pair = rep(groups, each = 10),
    y = (seq_len(10 * h))^1.5
  )
}
vs_variance <- function(design, type = NULL) {
  out <- if (is_null(type)) {
    as_svydesign(design)
  } else if (identical(type, "gen_boot")) {
    as_svrepdesign(
      design,
      type = type,
      variance_options = list(exact_vcov = TRUE)
    )
  } else {
    as_svrepdesign(design, type = type)
  }
  stats::vcov(survey::svytotal(~y, suppressWarnings(out)))[1]
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
for (groups in list(c(1, 1, 2, 2), c(1, 1, 1, 2, 2, 2))) {
    frame <- vs_frame_y(groups)
    s <- suppressMessages(execute(vs_design(), frame, seed = 1))
    expected <- vs_collapsed_variance(s$y * s$.weight, s$pair)
    reached <- character(0)
    for (type in list(NULL, "JKn", "BRR", "fay_gen_rep", "gen_boot")) {
      if (identical(type, "BRR") && length(groups) == 6L) {
        next
      }
      expect_equal(
        vs_variance(s, type),
        expected,
        tolerance = 1e-10,
        label = paste(
          c("linearization", type)[length(c(type, 1))],
          length(groups)
        )
      )
      reached <- c(reached, type %||% "linearization")
    }
    expect_identical(
      survey::degf(suppressWarnings(as_svydesign(s))),
      nrow(s) - length(unique(s$pair))
    )
  }
