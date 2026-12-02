# Extracted from test-certainty-bridge.R:577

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
drop_col <- certainty_tampered_file(path, function(doc) {
    doc$design$stages[[1]]$draw$certainty_plan$register <- lapply(
      doc$design$stages[[1]]$draw$certainty_plan$register,
      function(r) {
        r$take_2 <- NULL
        r
      }
    )
    doc
  })
expect_error(
    read_design(drop_col),
    class = "samplyr_error_design_file_malformed"
  )
frac_take <- certainty_tampered_file(path, function(doc) {
    doc$design$stages[[1]]$draw$certainty_plan$register[[1]]$take_2 <- 2.5
    doc
  })
expect_error(
    read_design(frac_take),
    class = "samplyr_error_design_file_malformed"
  )
string_cert <- certainty_tampered_file(path, function(doc) {
    doc$design$stages[[1]]$draw$certainty_plan$register <- lapply(
      doc$design$stages[[1]]$draw$certainty_plan$register,
      function(r) {
        r$certainty <- "yes"
        r
      }
    )
    doc
  })
expect_error(
    read_design(string_cert),
    class = "samplyr_error_design_file_malformed"
  )
bad_role <- certainty_tampered_file(path, function(doc) {
    doc$design$stages[[1]]$draw$certainty_plan$role <- "other"
    doc
  })
expect_error(
    read_design(bad_role),
    class = "samplyr_error_design_file_malformed"
  )
future <- certainty_tampered_file(path, function(doc) {
    doc$format_version <- 6
    doc
  })
expect_error(
    read_design(future),
    class = "samplyr_error_design_file_unsupported"
  )
