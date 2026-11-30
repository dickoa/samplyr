# Extracted from test-exante-expectation.R:290

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
exante_register <- function(n = 60) {
  data.frame(
    uid = seq_len(n),
    size = rep(c(2, 5, 3, 8, 4, 6), length.out = n),
    st = rep(c("x", "y"), length.out = n),
    ea = rep(paste0("e", seq_len(n / 5)), each = 5),
    eapop = rep(
      c(10, 20, 30, 40, 15, 25, 35, 45, 12, 22, 32, 42),
      length.out = n / 5
    ) |>
      rep(each = 5)
  )
}
expect_matches_execution <- function(
  design,
  register = exante_register(),
  seed = 1
) {
  resolved <- exante_expectation(design, register, key = uid)
  sample <- execute(design, register, seed = seed)

  expect_identical(nrow(resolved), nrow(register))
  expect_identical(resolved$uid, register$uid)
  expect_equal(
    resolved$expectation[match(sample$uid, resolved$uid)],
    1 / sample$.weight
  )
  resolved
}
hits_frame <- function() {
  data.frame(
    id = 1:8,
    size = c(1, 1, 2, 4, 8, 16, 16, 16),
    block = rep(c("p", "q"), each = 4),
    half = c("a", "a", "a", "a", "a", "b", "b", "b")
  )
}
pps_hit_methods <- c(
  "pps_multinomial",
  "pps_chromy",
  "pps_systematic_mr",
  "cube_wr"
)

# test -------------------------------------------------------------------------
frame <- hits_frame()
total <- tapply(frame$size, frame$half, sum)
expected <- 4 * frame$size / unname(total[frame$half])
expect_gt(max(expected[frame$half == "a"]), 1)
expect_gt(max(expected[frame$half == "b"]), 1)
for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    design <- sampling_design() |>
      stratify_by(half, alloc = "equal") |>
      draw(n = 8, method = method, mos = size)
    got <- exante_expectation(design, frame, key = id)
    expect_equal(got$expectation, expected, tolerance = 1e-12, info = method)
  }
