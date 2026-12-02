# Extracted from test-exante-expectation.R:1194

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
    block_size = rep(c(8, 56), each = 4),
    pair = rep(c("p1", "p2", "q1", "q2"), each = 2),
    half = c("a", "a", "a", "a", "a", "b", "b", "b")
  )
}
two_stage_hits <- function(first, n_first, second, n_second, ...) {
  design <- sampling_design() |> add_stage() |> cluster_by(block)
  design <- if (first %in% c("srswr", "srswor")) {
    draw(design, n = n_first, method = first)
  } else {
    draw(design, n = n_first, method = first, mos = block_size)
  }
  design <- design |> add_stage()
  if (second %in% c("srswr", "srswor")) {
    draw(design, n = n_second, method = second, ...)
  } else {
    draw(design, n = n_second, method = second, mos = size, ...)
  }
}
pps_hit_methods <- c(
  "pps_multinomial",
  "pps_chromy",
  "pps_systematic_mr",
  "cube_wr"
)
exante_stack_population <- function() {
  data.frame(
    person_id = 1:60,
    y = as.numeric(1:60),
    size = rep(c(2, 5, 3, 8, 4, 6), length.out = 60),
    in_a = rep(c(TRUE, FALSE), times = c(40, 20)),
    in_b = rep(c(FALSE, TRUE), times = c(20, 40))
  )
}
exante_stack <- function(population = exante_stack_population()) {
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  stack_frames(
    a = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size) |>
      execute(register_a, seed = 1),
    b = sampling_design() |>
      draw(n = 20) |>
      execute(register_b, seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = person_id,
    overlaps = exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(person_id = "person_id")
    )
  )
}
local_id_registers <- function() {
  a <- data.frame(
    id = 1:4,
    local = 1:4,
    size = 1:4,
    y = 1:4,
    in_a = TRUE,
    in_b = TRUE
  )
  list(a = a, b = transform(a, local = rev(local)))
}
local_id_stack <- function(by) {
  registers <- local_id_registers()
  stack_frames(
    a = sampling_design() |> draw(frac = 1) |> execute(registers$a, seed = 1),
    b = sampling_design() |>
      draw(n = 5, method = "pps_multinomial", mos = size) |>
      execute(registers$b, seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = exante_overlaps(frames = registers, by = by)
  )
}

# test -------------------------------------------------------------------------
register_a <- data.frame(
    id = 1:3,
    y = 1,
    size = c(1e-8, 1, 1),
    u = c(1e-12, 0.1, 0.2),
    in_a = TRUE,
    in_b = c(FALSE, TRUE, TRUE)
  )
register_b <- register_a[2:3, ]
a <- sampling_design() |>
    draw(n = 2, method = "pps_poisson", mos = size, prn = u) |>
    execute(register_a, seed = 1)
b <- sampling_design() |> draw(frac = 1) |> execute(register_b, seed = 2)
expect_identical(sort(a$id), 1:3)
stack <- function(overlaps, component = a) {
    withCallingHandlers(
      stack_frames(
        a = component,
        b = b,
        membership = c(a = "in_a", b = "in_b"),
        key = id,
        overlaps = overlaps
      ),
      samplyr_warning_mos_zero = function(w) invokeRestart("muffleWarning")
    )
  }
