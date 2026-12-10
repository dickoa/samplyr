# Extracted from test-serialize.R:2528

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
sans_timestamp <- function(x) {
  meta <- attr(x, "metadata")
  meta$executed_at <- NULL
  attr(x, "metadata") <- meta
  x
}
sample_data <- function(x) {
  out <- as.data.frame(x)
  attributes(out) <- attributes(out)[c("names", "class", "row.names")]
  out
}
chain_design <- function() {
  sampling_design() |>
    add_stage("Clusters") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2) |>
    add_stage("Units") |>
    draw(n = 2)
}
expect_replays <- function(x, frame, replay_frame = frame) {
  path <- withr::local_tempfile(
    fileext = ".json",
    .local_envir = parent.frame()
  )
  write_design(x, path, frame = frame)
  from_file <- replay_design(read_design(path), replay_frame)
  from_memory <- replay_design(x, replay_frame)
  expect_identical(
    lapply(as.data.frame(from_file), identity),
    lapply(as.data.frame(x), identity)
  )
  expect_identical(
    lapply(as.data.frame(from_memory), identity),
    lapply(as.data.frame(x), identity)
  )
  invisible(path)
}
serialize_unwritable_stack <- function() {
  population <- data.frame(
    id = 1:6,
    in_a = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    in_b = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  )
  registers <- list(
    a = population[population$in_a, , drop = FALSE],
    b = population[population$in_b, , drop = FALSE]
  )
  # Take-all draws record no seed, so the independence warning stays out.
  component <- function(rows) {
    sampling_design() |>
      draw(n = nrow(rows)) |>
      execute(rows)
  }
  stack_frames(
    a = component(registers$a),
    b = component(registers$b),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = exante_overlaps(registers, by = c(id = "id"))
  )
}
serialize_shared_component_stack <- function() {
  households <- data.frame(hh = paste0("h", 1:20), stringsAsFactors = FALSE)
  people <- data.frame(
    person = paste0("p", 1:40),
    hh = rep(paste0("h", 1:20), each = 2),
    in_a = TRUE,
    in_b = rep(c(FALSE, TRUE), 20),
    stringsAsFactors = FALSE
  )
  shared <- share_weights(
    sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(households, seed = 3),
    targets = people,
    links = people,
    by = c(hh = "hh"),
    to = c(person = "person"),
    within = hh,
    multiplicity = complete_links()
  )
  in_b <- people[people$in_b, , drop = FALSE]
  list(
    households = households,
    in_b = in_b,
    shared = shared,
    stack = stack_frames(
      a = shared,
      b = sampling_design() |>
        draw(n = 10, method = "srswor") |>
        execute(in_b, seed = 4),
      membership = c(a = "in_a", b = "in_b"),
      key = person
    )
  )
}
stack_population <- function() {
  data.frame(
    id = 1:40,
    y = (1:40) * 1.5,
    in_a = rep(TRUE, 40),
    in_b = rep(c(FALSE, TRUE), each = 20),
    pa = 0.25,
    pb = rep(c(0, 0.4), each = 20)
  )
}
stack_registers <- function(population = stack_population()) {
  list(a = population, b = population[population$in_b, , drop = FALSE])
}
stack_fixture <- function(overlaps = NULL, registers = stack_registers()) {
  stack_frames(
    a = sampling_design() |>
      draw(n = 10, method = "srswor") |>
      execute(registers$a, seed = 11),
    b = sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(registers$b, seed = 22),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = overlaps
  )
}
shared_source_register <- function() {
  data.frame(hh = paste0("h", 1:20), stringsAsFactors = FALSE)
}
shared_target_register <- function() {
  data.frame(
    person = paste0("p", 1:40),
    hh = rep(paste0("h", 1:20), each = 2),
    importance = rep(c(1, 2), 20),
    household_total = 3,
    # Differs from the one link each person has, so a replay that counted
    # the links instead would change the weights.
    population_links = rep(c(1, 2), 20),
    stringsAsFactors = FALSE
  )
}
shared_sample_fixture <- function(...) {
  people <- shared_target_register()
  share_weights(
    sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(shared_source_register(), seed = 3),
    targets = people,
    links = people,
    by = c(hh = "hh"),
    to = c(person = "person"),
    ...
  )
}
prn_frame <- function() {
  set.seed(9)
  data.frame(
    id = 1:200,
    u = runif(200),
    x = rpois(200, 20) + 1,
    g = rep(c("a", "b"), 100)
  )
}

# test -------------------------------------------------------------------------
frame <- prn_frame()
s <- execute(sampling_design() |> draw(n = 20, prn = u), frame)
json <- design_json(s, frame = frame)
stripped <- sub(',"random_stream":false', "", json, fixed = TRUE)
expect_false(identical(stripped, json))
expect_error(
    replay_design(read_design(stripped), frame),
    class = "samplyr_error_receipt_no_seed"
  )
