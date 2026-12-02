# Extracted from test-variance-strata.R:300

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

# test -------------------------------------------------------------------------
for (build in list(
    function(d) draw(d, frac = 0.2, method = "bernoulli"),
    function(d) draw(d, n = 1, method = "srswr"),
    function(d) draw(d, n = 2, method = "pps_multinomial", mos = y)
  )) {
    expect_error(
      build(sampling_design() |> stratify_by(region, variance_strata = pair)),
      class = "samplyr_error_variance_strata_unsupported"
    )
  }
doc <- jsonlite::fromJSON(
    design_json(
      sampling_design() |> stratify_by(region) |> draw(n = 1, method = "srswr")
    ),
    simplifyVector = FALSE
  )
doc$design$stages[[1]]$strata$variance_strata <- list("pair")
expect_error(
    read_design(as.character(jsonlite::toJSON(
      doc,
      auto_unbox = TRUE,
      null = "null"
    ))),
    class = "samplyr_error_variance_strata_unsupported"
  )
