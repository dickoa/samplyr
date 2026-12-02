# Extracted from test-variance-strata.R:42

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
expect_error(
    sampling_design() |> stratify_by(region, variance_strata = "pair"),
    class = "samplyr_error_variance_strata_argument"
  )
expect_error(
    sampling_design() |> stratify_by(region, variance_strata = region),
    class = "samplyr_error_variance_strata_argument"
  )
expect_error(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 2) |>
      add_stage() |>
      stratify_by(zone, variance_strata = pair),
    class = "samplyr_error_variance_strata_unsupported"
  )
