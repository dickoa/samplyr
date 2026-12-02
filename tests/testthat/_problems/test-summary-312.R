# Extracted from test-summary.R:312

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
frame <- data.frame(
    id = seq_len(40000),
    stratum = rep(c("small", "large"), c(10000, 30000))
  )
sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 1) |>
    execute(frame, seed = 7)
txt <- paste(capture.output(summary(sample)), collapse = "\n")
expect_match(txt, "N_h 10,000-30,000", fixed = TRUE)
