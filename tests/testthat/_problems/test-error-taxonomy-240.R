# Extracted from test-error-taxonomy.R:240

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
corrupt_design_file <- function(
  design,
  pattern,
  replacement,
  fixed = TRUE,
  frame = NULL
) {
  path <- tempfile(fileext = ".json")
  # Without its frame, a written sample warns that replay cannot be verified.
  write_design(design, path, frame = frame)
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  edited <- sub(pattern, replacement, text, fixed = fixed)
  # A pattern that stopped matching would leave a valid design behind.
  expect_false(identical(edited, text))
  out <- tempfile(fileext = ".json")
  writeLines(edited, out)
  out
}
taxonomy_frame <- function() {
  data.frame(
    id = 1:60,
    region = rep(c("A", "B", "C"), each = 20),
    stringsAsFactors = FALSE
  )
}

# test -------------------------------------------------------------------------
frame <- taxonomy_frame()
strata <- function() sampling_design() |> stratify_by(region)
n_df <- function(values) {
    data.frame(region = c("A", "B", "C"), n = values)
  }
expect_error(
    strata() |> draw(n = n_df(c(NA, 2, 2))),
    class = "samplyr_error_alloc_n_non_finite"
  )
expect_error(
    strata() |> draw(n = c(A = -Inf, B = 2, C = 2)),
    class = "samplyr_error_alloc_n_non_finite"
  )
expect_error(
    strata() |> draw(n = Inf),
    class = "samplyr_error_alloc_n_non_finite"
  )
expect_error(
    strata() |> draw(n = n_df(c(-1, 2, 2))),
    class = "samplyr_error_alloc_n_bounds"
  )
expect_error(
    strata() |> draw(n = -1),
    class = "samplyr_error_alloc_n_bounds"
  )
expect_error(
    strata() |> draw(n = n_df(c(2.5, 2, 2))),
    class = "samplyr_error_alloc_n_integer"
  )
expect_error(
    strata() |> draw(n = 2.5),
    class = "samplyr_error_alloc_n_integer"
  )
design <- strata() |> draw(n = n_df(c(11, 12, 13)))
expect_error(
    execute(
      read_design(corrupt_design_file(design, '"n": 11', '"n": null')),
      frame,
      seed = 1
    ),
    class = "samplyr_error_alloc_n_non_finite"
  )
