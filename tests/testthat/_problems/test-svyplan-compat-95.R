# Extracted from test-svyplan-compat.R:95

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
alloc_frame <- data.frame(
    stratum = c("X", "Y"),
    N = c(100, 200),
    sd = c(5, 10)
  )
alloc_obj <- svyplan::n_alloc(alloc_frame, n = 50, alloc = "neyman")
result <- samplyr:::coerce_svyplan_n(alloc_obj)
expect_type(result, "integer")
