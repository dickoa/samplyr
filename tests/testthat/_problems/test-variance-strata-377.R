# Extracted from test-variance-strata.R:377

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

# test -------------------------------------------------------------------------
routes <- list(
    one_call = function() {
      execute(vs_two_stage(), list(vs_psu(), vs_hh()), seed = 1)
    },
    continued = function() {
      first <- execute(vs_two_stage(), vs_psu(), stages = 1, seed = 1)
      execute(first, vs_hh(), seed = 2)
    },
    replayed = function() {
      s <- execute(vs_two_stage(), list(vs_psu(), vs_hh()), seed = 1)
      replay_design(
        read_design(design_json(s, frame = list(vs_psu(), vs_hh()))),
        list(vs_psu(), vs_hh())
      )
    }
  )
for (route in names(routes)) {
    s <- suppressMessages(suppressWarnings(routes[[route]]()))
    expect_true("pair" %in% names(s), label = route)
    expect_identical(
      s$pair,
      vs_psu()$pair[match(s$ea, vs_psu()$ea)],
      label = route
    )
    expect_true(
      "pair" %in% attr(s, "metadata")$integrity$cols,
      label = route
    )
  }
