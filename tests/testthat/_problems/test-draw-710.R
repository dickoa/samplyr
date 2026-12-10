# Extracted from test-draw.R:710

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
strata <- function() sampling_design() |> stratify_by(size)
expect_error(
    strata() |> draw(n = Inf),
    class = "samplyr_error_alloc_n_non_finite"
  )
for (method in c("srswr", "pps_multinomial", "pps_chromy")) {
    expect_error(
      strata() |>
        draw(
          n = c(S = 6, M = 6, L = Inf),
          method = method,
          mos = if (method != "srswr") x
        ),
      class = "samplyr_error_alloc_n_non_finite"
    )
  }
