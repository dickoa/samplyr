# Extracted from test-sort.R:90

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
vars <- list(c(1, 1, 2, 2), c(1, 2, 1, 2))
expect_identical(serp(!!!vars), serp(vars[[1]], vars[[2]]))
expect_identical(serp(!!!vars), c(1, 2, 4, 3))
