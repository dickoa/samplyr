# Extracted from test-exante-expectation.R:2025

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
hits_stack_population <- function() {
  data.frame(
    pid = 1:8,
    size = c(1, 1, 2, 2, 4, 8, 8, 8),
    y = c(3, 1, 4, 1, 5, 9, 2, 6),
    block = rep(c("u", "v", "w", "x"), each = 2),
    in_a = rep(c(TRUE, FALSE), times = c(6, 2)),
    in_b = rep(c(FALSE, TRUE), times = c(2, 6)),
    in_c = rep(c(FALSE, TRUE), times = c(4, 4))
  )
}
hits_stack_expected <- function(population = hits_stack_population()) {
  cbind(
    a = ifelse(population$in_a, 3 / 6, 0),
    b = ifelse(population$in_b, 8 * population$size / 32, 0),
    c = ifelse(population$in_c, 6 / 4, 0)
  )
}
hits_stack <- function(frames = c("a", "b"), seed_b = 4) {
  population <- hits_stack_population()
  registers <- list(
    a = population[population$in_a, , drop = FALSE],
    b = population[population$in_b, , drop = FALSE],
    c = population[population$in_c, , drop = FALSE]
  )[frames]
  designs <- list(
    a = sampling_design() |> draw(n = 3),
    b = sampling_design() |>
      draw(n = 8, method = "pps_multinomial", mos = size),
    c = sampling_design() |> draw(n = 6, method = "srswr")
  )[frames]
  seeds <- c(a = 1, b = seed_b, c = 2)
  samples <- lapply(frames, function(nm) {
    execute(designs[[nm]], registers[[nm]], seed = seeds[[nm]])
  })
  names(samples) <- frames
  do.call(
    stack_frames,
    c(
      samples,
      list(
        membership = stats::setNames(paste0("in_", frames), frames),
        key = quote(pid),
        overlaps = exante_overlaps(frames = registers, by = c(pid = "pid"))
      )
    )
  )
}

# test -------------------------------------------------------------------------
frame <- data.frame(
    psu = rep(1:3, each = 3),
    id = 1:9,
    size1 = rep(c(1e-160, 1, 1), each = 3),
    size2 = rep(c(1e-160, 1, 1), 3),
    u = rep(c(1e-200, 0.1, 0.2), each = 3),
    v = rep(c(2e-200, 0.11, 0.21), 3)
  )
second <- function(design) {
    draw(
      design,
      n = 1,
      method = "pps_poisson",
      mos = size2,
      prn = v,
      on_empty = "silent"
    )
  }
first <- function(design) {
    draw(
      design,
      n = 1,
      method = "pps_poisson",
      mos = size1,
      prn = u,
      on_empty = "silent"
    )
  }
design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    first() |>
    add_stage() |>
    second()
expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_compound_weight"
  )
stage1 <- execute(design, frame, stages = 1, seed = 1)
expect_true(all(is.finite(stage1$.weight)))
expect_error(
    execute(stage1, frame, seed = 1),
    class = "samplyr_error_compound_weight"
  )
phase1 <- execute(sampling_design() |> first(), frame, seed = 1)
expect_true(all(is.finite(phase1$.weight)))
expect_error(
    execute(sampling_design() |> second(), phase1, seed = 1),
    class = "samplyr_error_compound_weight"
  )
expect_error(
    exante_expectation(design, frame, key = id),
    class = "samplyr_error_exante_unsupported"
  )
usual <- transform(frame, size1 = 1, size2 = 1, u = 0.9, v = 0.9)
expect_equal(
    exante_expectation(design, usual, key = id)$expectation,
    rep(1 / 9, 9)
  )
