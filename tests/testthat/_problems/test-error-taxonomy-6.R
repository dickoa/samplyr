# Extracted from test-error-taxonomy.R:6

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
expect_error(
    sampling_design() |>
      stratify_by(starts_with("zzz")),
    "bare column names"
  )
