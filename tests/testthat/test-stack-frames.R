## stack_frames(): overlapping frames over one target population

# The fixture takes every unit of each frame, so rows and domains are exact
# and no seed is recorded. Frame a holds units 1-4 and frame b units 3-6, so
# the domains are {1, 2} in a alone, {3, 4} in both, {5, 6} in b alone.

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

# Row order within a component is not a contract, so the view is sorted by
# key inside each component. The order of the component blocks is a contract.
frame_view <- function(frames) {
  view <- as.data.frame(frames)
  view[order(match(view$.frame, names(frames)), view$id), , drop = FALSE]
}

## The object

test_that("a stack is a collection, not a sample or a data frame", {
  frames <- frame_fixture()

  expect_s3_class(frames, "frame_stack")
  expect_false(inherits(frames, "tbl_sample"))
  expect_false(inherits(frames, "tbl_df"))
  expect_false(inherits(frames, "data.frame"))
  expect_identical(names(frames), c("a", "b"))
  expect_identical(
    attr(frames, "membership"),
    c(a = "in_a", b = "in_b")
  )
  expect_identical(attr(frames, "key"), "id")
})

test_that("the components come back out intact", {
  component_a <- frame_component("in_a")
  component_b <- frame_component("in_b")
  frames <- stack_frames(
    a = component_a,
    b = component_b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )

  expect_identical(frames[["a"]], component_a)
  expect_identical(frames[["b"]], component_b)
  expect_s3_class(frames[["a"]], "tbl_sample")
})

test_that("membership is stored as the mapping, in frame order", {
  # Given in the other order, so a stored copy of the argument would fail.
  frames <- stack_frames(
    a = frame_component("in_a"),
    b = frame_component("in_b"),
    membership = c(b = "in_b", a = "in_a"),
    key = id
  )
  expect_identical(attr(frames, "membership"), c(a = "in_a", b = "in_b"))
})

## The row-bound view

test_that("as.data.frame() labels the frame and the domain of every row", {
  view <- frame_view(frame_fixture())

  expect_identical(class(view), "data.frame")
  expect_false(is_tbl_sample(view))
  expect_identical(names(view)[1:2], c(".frame", ".domain"))
  expect_identical(view$id, c(1L, 2L, 3L, 4L, 3L, 4L, 5L, 6L))
  expect_identical(view$.frame, c(rep("a", 4), rep("b", 4)))
  expect_identical(
    view$.domain,
    c("a", "a", "a+b", "a+b", "a+b", "a+b", "b", "b")
  )
})

test_that("the view is a copy: editing it does not reach the components", {
  component_a <- frame_component("in_a")
  frames <- stack_frames(
    a = component_a,
    b = frame_component("in_b"),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )

  view <- as.data.frame(frames)
  view$.weight <- 0
  view$in_a <- FALSE

  expect_identical(frames[["a"]], component_a)
  expect_true(all(frames[["a"]]$.weight > 0))
})

test_that("components may carry different columns, and the view fills them", {
  # Only the membership columns and the key must be in every component.
  population <- frame_population()
  with_extra <- population
  with_extra$listed_at <- "2026"

  frames <- stack_frames(
    a = frame_component("in_a", with_extra),
    b = frame_component("in_b", population),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )

  view <- frame_view(frames)
  expect_identical(view$listed_at, c(rep("2026", 4), rep(NA_character_, 4)))
})

test_that("the view carries the membership columns statistical code reads", {
  view <- as.data.frame(frame_fixture())
  expect_true(all(c("in_a", "in_b") %in% names(view)))
  expect_identical(view$in_a & view$in_b, view$.domain == "a+b")
})

## Domain labels

test_that("domain labels do not depend on the order the frames were given", {
  forward <- frame_view(frame_fixture())
  backward <- frame_view(stack_frames(
    b = frame_component("in_b"),
    a = frame_component("in_a"),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  ))

  expect_identical(
    forward$.domain[forward$.frame == "a"],
    backward$.domain[backward$.frame == "a"]
  )
  expect_identical(
    sort(unique(forward$.domain)),
    sort(unique(backward$.domain))
  )
})

test_that("domain labels sort in byte order, not the session collation", {
  # Byte order gives "B+a", where most locales would give "a+B".
  population <- data.frame(
    id = 1:4,
    in_B = c(TRUE, TRUE, FALSE, FALSE),
    in_a = c(TRUE, FALSE, TRUE, TRUE)
  )
  frames <- stack_frames(
    B = frame_component("in_B", population),
    a = frame_component("in_a", population),
    membership = c(B = "in_B", a = "in_a"),
    key = id
  )

  view <- as.data.frame(frames)
  expect_identical(view$.domain[view$id == 1L], c("B+a", "B+a"))
  expect_identical(view$.domain[view$id == 2L], "B")
})

test_that("domains at K = 3 come from the membership columns", {
  population <- data.frame(
    id = 1:7,
    in_a = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
    in_b = c(FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, FALSE),
    in_c = c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  frames <- stack_frames(
    a = frame_component("in_a", population),
    b = frame_component("in_b", population),
    c = frame_component("in_c", population),
    membership = c(a = "in_a", b = "in_b", c = "in_c"),
    key = id
  )

  view <- as.data.frame(frames)
  by_unit <- vapply(
    1:7,
    function(u) view$.domain[view$id == u][[1]],
    character(1)
  )
  expect_identical(
    by_unit,
    c("a", "a+b", "a+c", "a+b+c", "b", "b+c", "c")
  )
  # Seven of them, which is 2^3 - 1: the population fills the lattice.
  expect_identical(sort(unique(view$.domain)), sort(by_unit))
})

test_that("domains at K = 4 are labelled by the whole frame set", {
  population <- data.frame(
    id = 1:3,
    in_a = c(TRUE, TRUE, FALSE),
    in_b = c(TRUE, TRUE, FALSE),
    in_c = c(TRUE, FALSE, TRUE),
    in_d = c(TRUE, FALSE, TRUE)
  )
  frames <- stack_frames(
    a = frame_component("in_a", population),
    b = frame_component("in_b", population),
    c = frame_component("in_c", population),
    d = frame_component("in_d", population),
    membership = c(a = "in_a", b = "in_b", c = "in_c", d = "in_d"),
    key = id
  )

  view <- as.data.frame(frames)
  expect_identical(unique(view$.domain[view$id == 1L]), "a+b+c+d")
  expect_identical(unique(view$.domain[view$id == 2L]), "a+b")
  expect_identical(unique(view$.domain[view$id == 3L]), "c+d")
})

## Components

test_that("a key of several columns names a unit by all of them", {
  # Unit numbers restart in each region.
  population <- data.frame(
    region = rep(c("N", "S"), each = 6),
    id = rep(1:6, 2),
    in_a = rep(c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE), 2),
    in_b = rep(c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE), 2)
  )
  a <- frame_component("in_a", population, seed = 1)
  b <- frame_component("in_b", population, seed = 2)
  frames <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = c(region, id)
  )
  expect_identical(attr(frames, "key"), c("region", "id"))
  expect_output(print(frames), "key region and id")
  expect_error(
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    "repeats",
    class = "samplyr_error_stack_frames_key"
  )

  # A unit is matched on both columns: unit 3 of the north disagrees.
  conflicted <- b
  conflicted$in_a[conflicted$region == "N" & conflicted$id == 3] <- FALSE
  expect_error(
    stack_frames(
      a = a,
      b = conflicted,
      membership = c(a = "in_a", b = "in_b"),
      key = c(region, id)
    ),
    "region = N, id = 3",
    class = "samplyr_error_stack_frames_membership_conflict"
  )

  # The file writes the key as its columns, and replays it.
  path <- withr::local_tempfile(fileext = ".json")
  rows <- function(col) population[population[[col]], , drop = FALSE]
  write_design(frames, path, frame = list(a = rows("in_a"), b = rows("in_b")))
  expect_true(any(grepl(
    '"key": ["region", "id"]',
    readLines(path),
    fixed = TRUE
  )))
  replayed <- replay_design(
    read_design(path),
    list(a = rows("in_a"), b = rows("in_b"))
  )
  expect_identical(attr(replayed, "key"), c("region", "id"))
})

test_that("fewer than two frames is refused", {
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      membership = c(a = "in_a"),
      key = id
    ),
    class = "samplyr_error_stack_frames_input"
  )
})

test_that("every frame must be named, and distinctly", {
  expect_error(
    stack_frames(
      frame_component("in_a"),
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_names"
  )
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      a = frame_component("in_b"),
      membership = c(a = "in_a"),
      key = id
    ),
    class = "samplyr_error_stack_frames_names"
  )
})

test_that("a frame name carrying the domain separator is refused", {
  population <- frame_population()
  names(population)[names(population) == "in_a"] <- "in_x"
  expect_error(
    stack_frames(
      `a+x` = frame_component("in_b"),
      b = frame_component("in_b"),
      membership = c(`a+x` = "in_b", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_separator"
  )
})

test_that("a component that is not an executed sample is refused", {
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_population(),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_input"
  )
})

test_that("a misspelled reserved argument is named, not left in the dots", {
  # `membership` and `key` follow `...`, so `membershp` is matched as a frame.
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_component("in_b"),
      membershp = c(a = "in_a", b = "in_b"),
      key = id
    ),
    regexp = "Did you mean",
    class = "samplyr_error_stack_frames_input"
  )
})

test_that("a replicated execution is refused as a component", {
  population <- frame_population()
  rows <- population[population$in_a, , drop = FALSE]
  replicated <- sampling_design() |>
    draw(n = 2) |>
    execute(rows, seed = 1, reps = 3)

  expect_error(
    stack_frames(
      a = replicated,
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_replicated_sample_unsupported"
  )
})

test_that("a tampered component is refused", {
  tampered <- frame_component("in_a")
  tampered$.weight <- tampered$.weight * 2

  expect_error(
    stack_frames(
      a = tampered,
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_modified_sample"
  )
})

## The membership mapping

test_that("membership must be given", {
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_component("in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
})

test_that("membership must be a named character vector naming every frame", {
  component_a <- frame_component("in_a")
  component_b <- frame_component("in_b")

  expect_error(
    stack_frames(
      a = component_a,
      b = component_b,
      membership = c("in_a", "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
  expect_error(
    stack_frames(
      a = component_a,
      b = component_b,
      membership = c(a = "in_a"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
  expect_error(
    stack_frames(
      a = component_a,
      b = component_b,
      membership = c(a = "in_a", b = "in_b", c = "in_c"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
})

test_that("two frames may not share one membership column", {
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_a"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
})

test_that("every component must carry every membership column", {
  partial <- frame_component("in_b")
  partial <- dplyr::select(partial, -"in_a")

  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = partial,
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership"
  )
})

test_that("integer 0/1 membership is refused rather than read", {
  population <- frame_population()
  population$in_b <- as.integer(population$in_b)

  expect_error(
    frame_fixture(population),
    class = "samplyr_error_stack_frames_membership_type"
  )
})

test_that("a missing membership is an error, not a domain", {
  population <- frame_population()
  population$in_b[[1]] <- NA

  expect_error(
    frame_fixture(population),
    class = "samplyr_error_stack_frames_membership_missing"
  )
})

test_that("a component false on its own frame is refused", {
  # The diagonal ties each column to its frame's register.
  population <- frame_population()
  population$in_a[[1]] <- FALSE
  rows <- population[population$id %in% 1:4, , drop = FALSE]

  expect_error(
    stack_frames(
      a = sampling_design() |> draw(n = 4) |> execute(rows),
      b = frame_component("in_b", population),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_membership_diagonal"
  )
})

# Two censuses of overlapping registers, 100 units in both. A's register
# says the overlap is not in B, B's says it is.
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

test_that("a unit whose components disagree on its membership is refused", {
  population <- conflict_population()
  register_a <- population[population$in_a, ]
  register_b <- population[population$in_b, ]
  register_a$in_b[register_a$pid > 100] <- FALSE

  expect_error(
    stack_frames(
      a = census_component(register_a, 1),
      b = census_component(register_b, 2),
      membership = c(a = "in_a", b = "in_b"),
      key = pid
    ),
    class = "samplyr_error_stack_frames_membership_conflict"
  )

  # One unit is enough, and keys compare as labels across factor and text.
  register_a <- population[population$in_a, ]
  register_a$in_b[register_a$pid == 150] <- FALSE
  register_a$pid <- as.character(register_a$pid)
  register_b$pid <- factor(register_b$pid)
  expect_error(
    stack_frames(
      a = census_component(register_a, 1),
      b = census_component(register_b, 2),
      membership = c(a = "in_a", b = "in_b"),
      key = pid
    ),
    class = "samplyr_error_stack_frames_membership_conflict"
  )
})

test_that("agreeing memberships stack, whatever the component shapes", {
  population <- conflict_population()
  register_a <- population[population$in_a, ]
  register_b <- population[population$in_b, ]
  one_row <- census_component(register_a[150, ], 3)
  with_replacement <- sampling_design() |>
    draw(n = 50, method = "pps_multinomial", mos = y) |>
    execute(register_b, seed = 1)
  expect_true(anyDuplicated(with_replacement$pid) > 0)

  expect_s3_class(
    stack_frames(
      a = one_row,
      b = with_replacement,
      membership = c(a = "in_a", b = "in_b"),
      key = pid
    ),
    "frame_stack"
  )
})

test_that("a data column named like a generated one is refused", {
  population <- frame_population()
  population$.domain <- "x"

  expect_error(
    frame_fixture(population),
    class = "samplyr_error_stack_frames_columns"
  )
})

## The key

test_that("key must be given as a bare column", {
  component_a <- frame_component("in_a")
  component_b <- frame_component("in_b")

  expect_error(
    stack_frames(
      a = component_a,
      b = component_b,
      membership = c(a = "in_a", b = "in_b")
    ),
    class = "samplyr_error_stack_frames_key"
  )
  expect_error(
    stack_frames(
      a = component_a,
      b = component_b,
      membership = c(a = "in_a", b = "in_b"),
      key = "id"
    ),
    class = "samplyr_error_stack_frames_key"
  )
})

test_that("key must be a column of every component", {
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_b"),
      key = person_id
    ),
    class = "samplyr_error_stack_frames_key"
  )
})

test_that("key must hold the same kind of value in every component", {
  population <- frame_population()
  text <- population
  text$id <- as.character(text$id)

  expect_error(
    stack_frames(
      a = frame_component("in_a", population),
      b = frame_component("in_b", text),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_error_stack_frames_key"
  )
})

test_that("a missing or repeated key is refused", {
  missing_key <- frame_population()
  missing_key$id[[1]] <- NA_integer_
  expect_error(
    frame_fixture(missing_key),
    class = "samplyr_error_stack_frames_key"
  )

  repeated <- frame_population()
  repeated$id[[2]] <- 1L
  expect_error(
    frame_fixture(repeated),
    class = "samplyr_error_stack_frames_key"
  )
})

test_that("a with-replacement component may repeat its key", {
  # The key repeats by construction, so the identity checked is the draw.
  population <- frame_population()
  rows <- population[population$in_a, , drop = FALSE]
  wr <- sampling_design() |>
    draw(n = 8, method = "srswr") |>
    execute(rows, seed = 4)

  expect_gt(sum(duplicated(wr$id)), 0)

  frames <- stack_frames(
    a = wr,
    b = frame_component("in_b", population),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_s3_class(frames, "frame_stack")
  expect_identical(nrow(as.data.frame(frames)), 12L)
})

test_that("a second phase keeps the hits of its first phase apart", {
  population <- frame_population()
  rows <- population[population$in_a, , drop = FALSE]
  wr <- sampling_design() |>
    draw(n = 8, method = "srswr") |>
    execute(rows, seed = 4)
  # Phase 2 takes every row, so it holds each repeated unit once per hit.
  phase2 <- execute(sampling_design() |> draw(frac = 1), wr, seed = 5)
  expect_gt(sum(duplicated(phase2$id)), 0)
  expect_false(".draw_1" %in% names(phase2))

  frames <- stack_frames(
    a = phase2,
    b = frame_component("in_b", population),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_identical(nrow(as.data.frame(frames)), 12L)
})

## Independence

# Frames a (ids 1 to 20) and b (ids 11 to 30) share the units 11 to 20.
# Bernoulli at rate 1/2 on the PRN u keeps the units with u below 1/2.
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

test_that("frames drawn on the same PRNs are not read as independent", {
  skip_if_not_installed("survey")
  population <- coupled_population()
  # Both frames keep the overlap units with u < 1/2, whatever the seeds.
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
  # The rows and weights stay, one per selection in each frame.
  expect_identical(
    nrow(as.data.frame(stack)),
    sum(population$u[1:20] < 0.5) + sum(population$u[11:30] < 0.5)
  )

  # PRNs of their own, or a column of the same name holding other values,
  # couple nothing.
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
    expect_s3_class(suppressWarnings(as_svydesign(stack)), "multiframe")
  }
  # A take-all component draws nothing on its PRNs.
  census <- suppressMessages(execute(
    sampling_design() |> draw(frac = 1),
    population[population$in_b, ]
  ))
  stack <- stack_frames(
    a = coupled_draw(population, "in_a", "u", 1),
    b = census,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_length(attr(stack, "prn_coupled"), 0L)
})

test_that("frames couple when most of their common units share a PRN", {
  # Ten units in both frames, each selected by Bernoulli at rate 1/2 since
  # every PRN is below 1/2. Frame b repeats frame a's PRN on k of them.
  stacked <- function(k) {
    u <- (1:10) / 40
    w <- u + 0.001
    w[seq_len(k)] <- u[seq_len(k)]
    population <- data.frame(id = 1:10, u = u, w = w, in_a = TRUE, in_b = TRUE)
    stack_frames(
      a = coupled_draw(population, "in_a", "u", 1),
      b = coupled_draw(population, "in_b", "w", 2),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )
  }
  # One tie is a chance a coarse PRN can give, and half is no majority.
  expect_length(attr(stacked(1), "prn_coupled"), 0L)
  expect_length(attr(stacked(5), "prn_coupled"), 0L)
  expect_identical(attr(stacked(6), "prn_coupled"), "a and b")
  # Fewer ties are named, with their counts, and the exports warn.
  expect_identical(attr(stacked(1), "prn_tied"), "a and b (1 of 10 units)")
  expect_identical(attr(stacked(5), "prn_tied"), "a and b (5 of 10 units)")
  expect_length(attr(stacked(0), "prn_tied"), 0L)
  skip_if_not_installed("survey")
  for (k in c(1L, 5L)) {
    expect_warning(
      as_svydesign(stacked(k)),
      class = "samplyr_warning_frame_stack_prn_shared"
    )
  }
  expect_no_warning(
    as_svydesign(stacked(0)),
    class = "samplyr_warning_frame_stack_prn_shared"
  )
})

## One unit of five shares its PRN and holds the whole outcome: its selection
## is common to the frames, so adding their variances halves the variance.
## A minority of ties was not reported at all.
test_that("a minority of shared PRNs that carries the variance is reported", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:5, a = TRUE, b = TRUE, y = c(100, 0, 0, 0, 0))
  frame_a <- transform(frame, u = c(.2, .11, .33, .71, .91))
  frame_b <- transform(frame, u = c(.2, .12, .34, .72, .92))
  design <- sampling_design() |> draw(frac = 0.5, method = "bernoulli", prn = u)
  stack <- stack_frames(
    a = execute(design, frame_a, seed = 1),
    b = execute(design, frame_b, seed = 2),
    key = id,
    membership = c(a = "a", b = "b"),
    overlaps = exante_overlaps(
      list(a = frame_a, b = frame_b),
      by = c(id = "id")
    )
  )
  expect_identical(attr(stack, "prn_tied"), "a and b (1 of 5 units)")
  expect_warning(
    as_svydesign(stack),
    class = "samplyr_warning_frame_stack_prn_shared"
  )
  expect_warning(
    as_svrepdesign(stack, type = "rwyb", replicates = 20),
    class = "samplyr_warning_frame_stack_prn_shared"
  )
})

test_that("the tie count comes from a source that holds the ties", {
  # The register compares more units but ties none of them, so the
  # sample's count is reported.
  counts <- list(c(common = 4L, tied = 1L), c(common = 9L, tied = 0L))
  expect_identical(prn_tie_phrase("a and b", counts), "a and b (1 of 4 units)")
  counts[[2]][["tied"]] <- 2L
  expect_identical(prn_tie_phrase("a and b", counts), "a and b (2 of 9 units)")
})

test_that("registers show PRNs shared by units only one frame selected", {
  skip_if_not_installed("survey")
  # The overlap units all have u above 1/2, so neither frame selects one of
  # them, and only the registers carry the shared values.
  population <- coupled_population()
  population$u[11:20] <- 0.7
  a <- coupled_draw(population, "in_a", "u", 1)
  b <- coupled_draw(population, "in_b", "u", 2)
  expect_length(intersect(a$id, b$id), 0L)
  without <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_length(attr(without, "prn_coupled"), 0L)
  with <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = exante_overlaps(
      list(
        a = population[population$in_a, ],
        b = population[population$in_b, ]
      ),
      by = c(id = "id")
    )
  )
  expect_identical(attr(with, "prn_coupled"), "a and b")
  expect_error(
    as_svrepdesign(with, estimator = "expected"),
    class = "samplyr_error_frame_stack_coupled"
  )
})

test_that("frames are coupled by the PRNs they drew on, not the column", {
  skip_if_not_installed("survey")
  population <- coupled_population()
  b <- coupled_draw(population, "in_b", "u", 2)
  # The PRN column edited after the draw still shows the values drawn on.
  b$u <- b$u + 0.01
  stack <- stack_frames(
    a = coupled_draw(population, "in_a", "u", 1),
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_identical(attr(stack, "prn_coupled"), "a and b")
  expect_error(
    as_svydesign(stack),
    class = "samplyr_error_frame_stack_coupled"
  )

  # The same at a first stage of clusters, recorded for the stage below.
  clusters <- data.frame(
    id = 1:30,
    psu = rep(1:10, each = 3),
    u = rep((1:10 - 0.5) / 10, each = 3),
    m = rep(1:10, each = 3),
    in_a = TRUE,
    in_b = TRUE
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_sps", mos = m, prn = u) |>
    add_stage() |>
    draw(n = 2)
  a <- suppressMessages(execute(design, clusters, seed = 1))
  b <- suppressMessages(execute(design, clusters, seed = 5))
  b$u <- b$u + 0.001
  stack <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_identical(attr(stack, "prn_coupled"), "a and b")
})

test_that("one seed used by two frames warns", {
  expect_warning(
    stack_frames(
      a = frame_component("in_a", seed = 7),
      b = frame_component("in_b", seed = 7),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    class = "samplyr_warning_frame_seed_reused"
  )
})

test_that("distinct seeds and absent seeds do not warn", {
  population <- frame_population()

  expect_no_warning(
    stack_frames(
      a = frame_component("in_a", population, seed = 7),
      b = frame_component("in_b", population, seed = 8),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )
  )
  # A take-all component records no seed, so it is never compared.
  expect_no_warning(frame_fixture(population))
  expect_no_warning(
    stack_frames(
      a = frame_component("in_a", population, seed = 7),
      b = frame_component("in_b", population),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )
  )
})

test_that("the seed warning names the frames that share the seed", {
  expect_warning(
    stack_frames(
      a = frame_component("in_a", seed = 7),
      b = frame_component("in_b", seed = 7),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    ),
    regexp = "a and b"
  )
})

## Composition with share_weights()

test_that("a shared-weight component may be stacked", {
  # One target population, reached through links and listed directly.
  dwellings <- data.frame(dwelling_id = 1:12)
  source_sample <- sampling_design() |>
    draw(n = 6) |>
    execute(dwellings, seed = 11)

  people <- data.frame(
    person_id = 1:12,
    dwelling_id = 1:12,
    in_reached = TRUE,
    in_list = rep(c(TRUE, FALSE), times = 6)
  )
  links <- data.frame(dwelling_id = 1:12, person_id = 1:12)

  shared <- share_weights(
    source_sample,
    targets = people,
    links = links,
    by = c(dwelling_id = "dwelling_id"),
    to = c(person_id = "person_id"),
    within = NULL,
    multiplicity = complete_links()
  )

  listed <- sampling_design() |>
    draw(n = 6) |>
    execute(people[people$in_list, ], seed = 12)

  frames <- stack_frames(
    reached = shared,
    list = listed,
    membership = c(reached = "in_reached", list = "in_list"),
    key = person_id
  )

  expect_s3_class(frames, "frame_stack")
  expect_false(is_null(attr(frames[["reached"]], "metadata")$weight_share))
  expect_identical(frames[["reached"]], shared)
})

## Reporting

test_that("print reports the frames, the key and what is not combined", {
  frames <- frame_fixture()
  output <- capture.output(print(frames))

  expect_true(any(grepl("Frame Stack", output)))
  expect_true(any(grepl("2 frames over key id", output)))
  expect_true(any(grepl("a: 4 rows, in_a, no seed", output)))
  expect_true(any(grepl("b: 4 rows, in_b, no seed", output)))
  expect_true(any(grepl("not composited here", output)))
})

test_that("summary reports the domains in canonical order", {
  frames <- frame_fixture()
  output <- capture.output(summary(frames))

  expect_true(any(grepl("2 frames \\| 8 rows \\| key id", output)))
  # Domain lines end in a row count, frame lines in a seed.
  domains <- grep(" rows$", output, value = TRUE)
  expect_identical(
    sub("^. ", "", domains),
    c("a: 2 rows", "a+b: 4 rows", "b: 2 rows")
  )
})

test_that("print returns its input invisibly", {
  frames <- frame_fixture()
  expect_identical(capture.output(returned <- print(frames)), {
    capture.output(print(frames))
  })
  expect_identical(returned, frames)
})

test_that("summary returns the figures it prints", {
  frames <- frame_fixture()
  summarized <- summary(frames)
  expect_s3_class(summarized, "summary_frame_stack")
  expect_false("stack" %in% names(summarized))
  expect_identical(summarized$n_frames, 2L)
  expect_identical(summarized$n_rows, 8L)
  expect_identical(summarized$key, "id")
  expect_identical(
    summarized$frames,
    tibble::tibble(
      frame = c("a", "b"),
      rows = c(4L, 4L),
      membership = c("in_a", "in_b"),
      seed = c(NA_real_, NA_real_)
    )
  )
  expect_identical(
    summarized$domains,
    tibble::tibble(domain = c("a", "a+b", "b"), rows = c(2L, 4L, 2L))
  )
  expect_null(summarized$coverage)

  expect_identical(
    capture.output(returned <- print(summarized)),
    capture.output(print(summary(frames)))
  )
  expect_identical(returned, summarized)
})

## Compositions with the longitudinal feature

test_that("a materialized occasion may be a component, and is refused at export", {
  skip_if_not_installed("survey")

  population <- data.frame(
    ea_id = sprintf("e%03d", 1:200),
    region = rep(c("N", "S"), each = 100),
    in_w = TRUE,
    in_o = TRUE,
    stringsAsFactors = FALSE
  )
  schedule <- data.frame(
    panel = rep(1:4, times = 4),
    period = rep(1:4, each = 4),
    active = c(
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      TRUE
    )
  )
  master <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 30) |>
    execute(population, seed = 42, panels = schedule)
  occasion <- execute(master, period = 1)
  other <- sampling_design() |> draw(n = 30) |> execute(population, seed = 9)

  # An occasion has membership and a key, which is all `stack_frames()` reads.
  stack <- stack_frames(
    w = occasion,
    o = other,
    membership = c(w = "in_w", o = "in_o"),
    key = ea_id
  )
  expect_s3_class(stack, "frame_stack")
  expect_identical(nrow(stack[["w"]]), nrow(occasion))
  expect_true(survey_phase_info(stack[["w"]])$is_twophase)

  # The inspection views take it, because they describe rather than estimate.
  expect_s3_class(as.data.frame(stack), "data.frame")
  expect_output(print(summary(stack)), "2 frames")

  # An occasion's second phase is an activation, not a selection, so both
  # refuse.
  expect_error(
    as_svydesign(stack),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  expect_error(as_svydesign(stack), regexp = "two-phase")
  expect_error(as_svydesign(stack), regexp = "\"w\"")
  expect_error(
    as_svrepdesign(stack, type = "bootstrap", replicates = 10),
    class = "samplyr_error_svrep_twophase_unsupported"
  )

  # The master is not two-phase, so the same stack built from it exports.
  from_master <- stack_frames(
    w = master,
    o = other,
    membership = c(w = "in_w", o = "in_o"),
    key = ea_id
  )
  expect_s3_class(as_svydesign(from_master), "multiframe")
})

test_that("a unit sampled in two frames states one chance in each", {
  population <- data.frame(
    id = 1:60,
    y = 1:60,
    in_a = rep(c(TRUE, FALSE), c(40, 20)),
    in_b = rep(c(FALSE, TRUE), c(20, 40))
  )
  population$pi_a <- ifelse(population$in_a, 10 / 40, 0)
  population$pi_b <- ifelse(population$in_b, 10 / 40, 0)
  a <- sampling_design() |>
    draw(n = 10) |>
    execute(population[population$in_a, ], seed = 1)
  b <- sampling_design() |>
    draw(n = 10) |>
    execute(population[population$in_b, ], seed = 2)
  both <- intersect(a$id, b$id)
  expect_gt(length(both), 0)
  overlaps <- declared_overlaps(a = "pi_a", b = "pi_b", scale = "probabilities")
  expect_no_error(stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = overlaps
  ))
  # Frame b drew those units with chance 1/4, which frame a's row restates.
  a$pi_b[a$id %in% both] <- 0.9
  expect_error(
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = overlaps
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("srvyr takes a frame stack through its replicate export", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  stack <- frame_fixture()
  rep <- suppressWarnings(srvyr::as_survey_rep(stack, type = "bootstrap"))
  expect_s3_class(rep, "tbl_svy")
  direct <- suppressWarnings(as_svrepdesign(stack, type = "bootstrap"))
  expect_identical(
    unclass(stats::weights(rep, type = "analysis")),
    unclass(stats::weights(direct, type = "analysis"))
  )
  # srvyr has no converter for survey's multiple-frame design.
  expect_error(
    srvyr::as_survey_design(stack),
    class = "samplyr_error_srvyr_unsupported"
  )
})

test_that("the key can name its column through .data", {
  k <- "id"
  stack <- stack_frames(
    a = frame_component("in_a"),
    b = frame_component("in_b"),
    membership = c(a = "in_a", b = "in_b"),
    key = .data[[k]]
  )
  expect_identical(attr(stack, "key"), "id")
  expect_error(
    stack_frames(
      a = frame_component("in_a"),
      b = frame_component("in_b"),
      membership = c(a = "in_a", b = "in_b"),
      key = "id"
    ),
    class = "samplyr_error_stack_frames_key"
  )
})
