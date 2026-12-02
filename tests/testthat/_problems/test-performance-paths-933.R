# Extracted from test-performance-paths.R:933

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
nan_frame <- data.frame(
    cl = c(1L, 1L, 2L, 2L),
    mos = c(10, 10, 20, 20),
    ctrl = c(NA_real_, NaN, 1, 1)
  )
d_ctrl <- sampling_design() |>
    cluster_by(cl) |>
    draw(n = 1, method = "pps_brewer", mos = mos, control = ctrl)
expect_error(
    execute(d_ctrl, nan_frame, seed = 1),
    class = "samplyr_error_frame_cluster_invariant"
  )
expect_error(
    frame_summary(d_ctrl, nan_frame),
    "ctrl",
    class = "samplyr_error_exante_unsupported"
  )
