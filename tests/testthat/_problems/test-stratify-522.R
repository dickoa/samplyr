# Extracted from test-stratify.R:522

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
v <- "region"
w <- "ea_id"
design <- sampling_design() |>
    stratify_by(.data[[v]], .data$urban_rural) |>
    cluster_by(.data[[w]]) |>
    draw(n = 2)
expect_identical(design$stages[[1]]$strata$vars, c("region", "urban_rural"))
expect_identical(design$stages[[1]]$clusters$vars, "ea_id")
bare <- sampling_design() |>
    stratify_by(region, urban_rural) |>
    cluster_by(ea_id) |>
    draw(n = 2)
expect_identical(
    as.data.frame(execute(design, bfa_eas, seed = 1)),
    as.data.frame(execute(bare, bfa_eas, seed = 1))
  )
