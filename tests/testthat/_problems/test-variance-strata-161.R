# Extracted from test-variance-strata.R:161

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

# test -------------------------------------------------------------------------
expect_error(
    read_design(vs_file_with(list(vars = list("region"), variance_strata = 1))),
    class = "samplyr_error_design_file_malformed"
  )
restored <- read_design(vs_file_with(list(
    vars = list("region"),
    variance_strata = list()
  )))
expect_null(restored$stages[[1]]$strata$variance_strata)
expect_error(
    read_design(vs_file_with(list(
      vars = list("region"),
      variance_strata = list("region")
    ))),
    class = "samplyr_error_variance_strata_argument"
  )
expect_error(
    read_design(vs_file_with(
      list(vars = list("zone"), variance_strata = list("pair")),
      stage = 2L
    )),
    class = "samplyr_error_variance_strata_unsupported"
  )
