# Extracted from test-draw.R:654

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
whole_frame <- function(n_large = 10) {
  data.frame(
    id = seq_len(60 + 30 + n_large),
    size = rep(c("S", "M", "L"), c(60, 30, n_large)),
    x = seq_len(60 + 30 + n_large)
  )
}

# test -------------------------------------------------------------------------
frame <- whole_frame(15)
design <- sampling_design() |>
    stratify_by(size) |>
    draw(n = c(S = 6, M = 6, L = Inf), on_capped = "error")
chance <- exante_expectation(design, frame, key = id)
expect_identical(
    unname(tapply(chance$expectation, frame$size, unique)[c("S", "M", "L")]),
    c(0.1, 0.2, 1)
  )
