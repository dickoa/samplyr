# Extracted from test-draw.R:307

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("A", "B"), n = c(1, NA_real_))),
    "finite numbers",
    class = "samplyr_error_alloc_n_non_finite"
  )
