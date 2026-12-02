# Extracted from test-variance-strata.R:122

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
design <- vs_file_design()
json <- design_json(design)
doc <- jsonlite::fromJSON(json, simplifyVector = FALSE)
expect_identical(doc$format_version, 6L)
expect_identical(doc$design$stages[[1]]$strata$variance_strata, list("pair"))
restored <- read_design(json)
expect_identical(restored$stages[[1]]$strata$variance_strata, "pair")
