# Extracted from test-stack-frames-overlaps.R:745

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
overlap_pi_a <- 10 / 40
overlap_pi_b <- 20 / 40
overlap_population <- function() {
  population <- data.frame(
    id = 1:60,
    y = as.numeric(1:60),
    in_a = rep(c(TRUE, FALSE), times = c(40, 20)),
    in_b = rep(c(FALSE, TRUE), times = c(20, 40))
  )
  population$pi_a <- ifelse(population$in_a, overlap_pi_a, 0)
  population$pi_b <- ifelse(population$in_b, overlap_pi_b, 0)
  population$w_a <- ifelse(population$in_a, 1 / overlap_pi_a, 0)
  population$w_b <- ifelse(population$in_b, 1 / overlap_pi_b, 0)
  population
}
overlap_component <- function(col, n, seed, population = overlap_population()) {
  sampling_design() |>
    draw(n = n) |>
    execute(population[population[[col]], , drop = FALSE], seed = seed)
}
overlap_fixture <- function(
  population = overlap_population(),
  overlaps = declared_overlaps(
    a = "pi_a",
    b = "pi_b",
    scale = "probabilities"
  )
) {
  stack_frames(
    a = overlap_component("in_a", 10, 1, population),
    b = overlap_component("in_b", 20, 2, population),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = overlaps
  )
}
hits_overlap_population <- function() {
  population <- data.frame(
    pid = 1:8,
    size = c(1, 1, 2, 2, 4, 8, 8, 8),
    y = c(3, 1, 4, 1, 5, 9, 2, 6),
    in_a = rep(c(TRUE, FALSE), times = c(6, 2)),
    in_b = rep(c(FALSE, TRUE), times = c(2, 6))
  )
  population$e_a <- ifelse(population$in_a, 3 / 6, 0)
  population$e_b <- ifelse(population$in_b, 8 * population$size / 32, 0)
  population$w_a <- ifelse(population$in_a, 1 / population$e_a, 0)
  population$w_b <- ifelse(population$in_b, 1 / population$e_b, 0)
  population
}
hits_overlap_registers <- function(population = hits_overlap_population()) {
  list(
    a = population[population$in_a, , drop = FALSE],
    b = population[population$in_b, , drop = FALSE]
  )
}
hits_overlap_stack <- function(
  for_a = hits_overlap_population(),
  for_b = hits_overlap_population(),
  scale = "probabilities"
) {
  cols <- if (scale == "probabilities") {
    c("e_a", "e_b")
  } else {
    c("w_a", "w_b")
  }
  stack_frames(
    a = sampling_design() |>
      draw(n = 3) |>
      execute(hits_overlap_registers(for_a)$a, seed = 1),
    b = sampling_design() |>
      draw(n = 8, method = "pps_multinomial", mos = size) |>
      execute(hits_overlap_registers(for_b)$b, seed = 4),
    membership = c(a = "in_a", b = "in_b"),
    key = pid,
    overlaps = declared_overlaps(a = cols[[1]], b = cols[[2]], scale = scale)
  )
}

# test -------------------------------------------------------------------------
population <- hits_overlap_population()
expect_identical(max(population$e_b), 2)
expect_identical(min(population$w_b[population$in_b]), 0.5)
for (scale in c("probabilities", "weights")) {
    stack <- hits_overlap_stack(scale = scale)
    expect_s3_class(stack, "frame_stack")
    for (nm in c("a", "b")) {
      pid <- stack[[nm]]$pid
      matrix <- frame_component_overlaps(stack, nm)
      expect_identical(
        unname(matrix),
        unname(cbind(population$e_a[pid], population$e_b[pid])),
        info = paste(scale, nm)
      )
    }
    # Both components carry a value past one for frame b.
    expect_gt(max(frame_component_overlaps(stack, "a")[, "b"]), 1)
    expect_gt(max(frame_component_overlaps(stack, "b")[, "b"]), 1)
  }
