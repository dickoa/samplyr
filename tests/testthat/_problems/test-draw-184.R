# Extracted from test-draw.R:184

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
expect_error(
    sampling_design() |> draw(n = NA_real_),
    "NA, NaN, or Inf",
    class = "samplyr_error_alloc_n_non_finite"
  )
