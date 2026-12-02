# Extracted from test-summary.R:297

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
stage <- list(
    pools = data.frame(
      pool_id = 1L,
      parent_unit = NA_integer_,
      N = 10L,
      n_target = NA_real_,
      n_expected = NA_real_,
      n_realized = NA_integer_,
      chance_status = "executed"
    ),
    selected = data.frame(
      pool_id = 1L,
      replicate = rep(1:2, c(5, 7))
    ),
    strata = NULL,
    chance_kind = "expected_hits",
    storage = "constant",
    scope = "universe",
    diagnostics = NULL
  )
txt <- paste(
    capture.output(samplyr:::summary_stage_realization(stage, TRUE)),
    collapse = "\n"
  )
expect_match(
    txt,
    "n = 5-7 draws across replicates (no FPC)",
    fixed = TRUE
  )
