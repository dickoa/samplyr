# Extracted from test-certainty-bridge.R:463

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
certainty_bridge_design <- function(plan = certainty_plan_fixture()) {
  sampling_design("bridge") |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    draw(n = plan)
}
certainty_tampered_file <- function(path, f) {
  doc <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  doc <- f(doc)
  out <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame())
  jsonlite::write_json(
    doc,
    out,
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null"
  )
  out
}

# test -------------------------------------------------------------------------
d <- certainty_bridge_design()
path <- withr::local_tempfile(fileext = ".json")
write_design(d, path)
doc <- jsonlite::fromJSON(path, simplifyVector = FALSE)
expect_identical(doc$format_version, 6L)
expect_identical(doc$design$stages[[1]]$draw$certainty_plan$role, "select")
expect_identical(doc$design$stages[[2]]$draw$certainty_plan$role, "take")
block <- doc$design$stages[[1]]$draw$certainty_plan
expect_identical(block$take_2, list(A = 10L, B = 10L))
expect_null(block$n_per_psu)
plain <- withr::local_tempfile(fileext = ".json")
write_design(sampling_design() |> draw(n = 10), plain)
expect_identical(
    jsonlite::fromJSON(plain, simplifyVector = FALSE)$format_version,
    5L
  )
