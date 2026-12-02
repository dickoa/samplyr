# Extracted from test-stack-frames.R:733

# prequel ----------------------------------------------------------------------
frame_population <- function() {
  data.frame(
    id = 1:6,
    in_a = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    in_b = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  )
}
frame_component <- function(col, population = frame_population(), seed = NULL) {
  rows <- population[population[[col]], , drop = FALSE]
  sampling_design() |>
    draw(n = nrow(rows)) |>
    execute(rows, seed = seed)
}
frame_fixture <- function(population = frame_population()) {
  stack_frames(
    a = frame_component("in_a", population),
    b = frame_component("in_b", population),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
}
frame_view <- function(frames) {
  view <- as.data.frame(frames)
  view[order(match(view$.frame, names(frames)), view$id), , drop = FALSE]
}
conflict_population <- function() {
  data.frame(
    pid = 1:300,
    y = as.numeric(1:300),
    in_a = rep(c(TRUE, FALSE), c(200, 100)),
    in_b = rep(c(FALSE, TRUE), c(100, 200))
  )
}
census_component <- function(rows, seed) {
  sampling_design() |> draw(n = nrow(rows)) |> execute(rows, seed = seed)
}
coupled_population <- function() {
  u <- rep(c(0.1, 0.3, 0.6, 0.8), length.out = 30)
  data.frame(
    id = 1:30,
    u = u,
    v = rev(u) + 0.05,
    y = (1:30)^2,
    in_a = 1:30 <= 20,
    in_b = 1:30 > 10
  )
}
coupled_draw <- function(population, member, prn, seed) {
  design <- sampling_design() |>
    draw(frac = 0.5, method = "bernoulli", prn = !!rlang::sym(prn))
  suppressMessages(execute(
    design,
    population[population[[member]], ],
    seed = seed
  ))
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
population <- coupled_population()
stack <- stack_frames(
    a = coupled_draw(population, "in_a", "u", 1),
    b = coupled_draw(population, "in_b", "u", 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
expect_identical(attr(stack, "prn_coupled"), "a and b")
expect_error(
    as_svydesign(stack),
    class = "samplyr_error_frame_stack_coupled"
  )
expect_error(
    as_svrepdesign(stack),
    class = "samplyr_error_frame_stack_coupled"
  )
expect_identical(nrow(as.data.frame(stack)), sum(population$u < 0.5) + 5L)
for (b in list(
    coupled_draw(population, "in_b", "v", 2),
    coupled_draw(transform(population, u = v), "in_b", "u", 2)
  )) {
    stack <- stack_frames(
      a = coupled_draw(population, "in_a", "u", 1),
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )
    expect_length(attr(stack, "prn_coupled"), 0L)
    expect_s3_class(suppressWarnings(as_svydesign(stack)), "svyimputationList")
  }
