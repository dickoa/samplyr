# Extracted from test-serialize.R:237

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      n = 12,
      method = "systematic",
      control = c(stratum, desc(mos), serp(cluster, y))
    )
json <- design_json(design)
payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
control_json <- payload$design$stages[[1]]$draw$control
expect_equal(payload$format_version, 5)
