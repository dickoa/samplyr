# Extracted from test-cluster.R:14

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
design <- sampling_design()
expect_error(cluster_by(design, starts_with("ea")), "bare column names")
