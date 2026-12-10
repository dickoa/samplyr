# Extracted from test-draw.R:670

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
for (method in c("bernoulli", "pps_brewer", "pps_sps")) {
    design <- sampling_design() |>
      stratify_by(size) |>
      draw(
        n = c(S = 6, M = 6, L = Inf),
        method = method,
        mos = if (method != "bernoulli") x
      )
    s <- execute(design, frame, seed = 2)
    expect_setequal(s$id[s$size == "L"], frame$id[frame$size == "L"])
    expect_identical(unique(s$.weight[s$size == "L"]), 1)
  }
