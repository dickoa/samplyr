## Declared overlaps and the expected estimator

# Equal-probability components give exact probabilities, 10 of 40 in frame a
# (units 1 to 40) and 20 of 40 in frame b (units 21 to 60). The expected weight
# is 4/3 on the overlap, 4 on a alone and 2 on b alone, and none of these
# numbers comes from samplyr.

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

## The record

test_that("the declared scale is stored, and the columns in frame order", {
  frames <- overlap_fixture()
  record <- attr(frames, "overlaps")

  expect_identical(record$scale, "probabilities")
  expect_identical(record$cols, c(a = "pi_a", b = "pi_b"))
})

test_that("a stack without overlaps records none", {
  frames <- stack_frames(
    a = overlap_component("in_a", 10, 1),
    b = overlap_component("in_b", 20, 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  expect_null(attr(frames, "overlaps"))
})

test_that("both scales normalize to the same probabilities", {
  probabilities <- overlap_fixture()
  weights <- overlap_fixture(
    overlaps = declared_overlaps(a = "w_a", b = "w_b", scale = "weights")
  )

  for (nm in c("a", "b")) {
    expect_equal(
      frame_component_overlaps(probabilities, nm),
      frame_component_overlaps(weights, nm)
    )
  }
})

test_that("a unit outside a frame has value 0 in that frame, not a probability", {
  frames <- overlap_fixture()
  component <- frames[["a"]]
  matrix <- frame_component_overlaps(frames, "a")

  expect_identical(colnames(matrix), c("a", "b"))
  expect_true(all(matrix[, "a"] == overlap_pi_a))
  expect_identical(matrix[, "b"] == 0, !component$in_b)
})

test_that("a saved stack design labels its declared scale", {
  population <- overlap_population()
  path <- withr::local_tempfile(fileext = ".json")
  write_design(
    overlap_fixture(),
    path,
    frame = list(
      a = population[population$in_a, ],
      b = population[population$in_b, ]
    )
  )
  # The line was printed indented under an empty label.
  output <- format(read_design(path))
  expect_identical(
    output[length(output)],
    "overlap  probabilities declared in pi_a, pi_b"
  )
})

test_that("print reports the declared scale", {
  output <- capture.output(print(overlap_fixture()))
  expect_true(any(grepl(
    "^         probabilities declared in [[:alnum:]_]+, [[:alnum:]_]+$",
    output
  )))
  expect_false(any(grepl(
    "declared",
    capture.output(print(stack_frames(
      a = overlap_component("in_a", 10, 1),
      b = overlap_component("in_b", 20, 2),
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )))
  )))
})

## The expected estimator

test_that("the expected weight is one over the sum of the probabilities", {
  skip_if_not_installed("survey")
  frames <- overlap_fixture()
  svy <- as_svydesign(frames, estimator = "expected")

  view <- as.data.frame(frames)
  weights <- stats::weights(svy)
  expect_equal(
    unname(weights[view$.domain == "a+b"]),
    rep(1 / (overlap_pi_a + overlap_pi_b), sum(view$.domain == "a+b"))
  )
  expect_equal(
    unname(weights[view$.domain == "a"]),
    rep(1 / overlap_pi_a, sum(view$.domain == "a"))
  )
  expect_equal(
    unname(weights[view$.domain == "b"]),
    rep(1 / overlap_pi_b, sum(view$.domain == "b"))
  )
})

test_that("the two declared scales give the same estimate", {
  skip_if_not_installed("survey")
  probabilities <- overlap_fixture()
  weights <- overlap_fixture(
    overlaps = declared_overlaps(a = "w_a", b = "w_b", scale = "weights")
  )

  expect_equal(
    coef(survey::svytotal(
      ~y,
      as_svydesign(probabilities, estimator = "expected")
    )),
    coef(survey::svytotal(~y, as_svydesign(weights, estimator = "expected")))
  )
})

test_that("the two routes agree on the expected point estimate", {
  skip_if_not_installed("survey")
  frames <- overlap_fixture()

  linearized <- coef(survey::svytotal(
    ~y,
    as_svydesign(frames, estimator = "expected")
  ))
  replicate <- coef(survey::svytotal(
    ~y,
    as_svrepdesign(
      frames,
      estimator = "expected",
      type = "bootstrap",
      replicates = 40
    )
  ))
  expect_equal(replicate, linearized)
})

test_that("the expected estimate differs from the constant one", {
  skip_if_not_installed("survey")
  # If they agreed, an export ignoring the overlaps entirely would pass.
  frames <- overlap_fixture()
  expect_false(isTRUE(all.equal(
    coef(survey::svytotal(~y, as_svydesign(frames, estimator = "expected"))),
    coef(survey::svytotal(~y, as_svydesign(frames)))
  )))
})

test_that("as_svydesign() passes the overlaps to survey as weights", {
  skip_if_not_installed("survey")
  # survey reads a matrix as weights when no non-zero entry is below one.
  frames <- overlap_fixture()
  supplied <- multiframe_overlap_weights(frames)

  expect_identical(names(supplied), c("a", "b"))
  for (matrix in supplied) {
    non_zero <- matrix[matrix > 0]
    expect_true(all(non_zero >= 1))
  }
  expect_true(all(supplied[["a"]][, "a"] == 1 / overlap_pi_a))
})

test_that("the weights passed to survey are correct where the values do not indicate the scale", {
  skip_if_not_installed("survey")
  # Frame a's matrix is all ones, which does not distinguish probabilities from
  # weights.
  population <- data.frame(
    id = 1:60,
    y = as.numeric(1:60),
    in_a = rep(c(TRUE, FALSE), times = c(20, 40)),
    in_b = TRUE,
    stratum = rep(c("shared", "other"), times = c(20, 40))
  )
  population$pi_a <- ifelse(population$in_a, 1, 0)
  population$pi_b <- ifelse(population$stratum == "shared", 1, 0.5)

  frames <- stack_frames(
    a = sampling_design() |>
      draw(n = 20) |>
      execute(population[population$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      stratify_by(stratum) |>
      draw(n = c(shared = 20, other = 20)) |>
      execute(population, seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = declared_overlaps(
      a = "pi_a",
      b = "pi_b",
      scale = "probabilities"
    )
  )

  supplied <- multiframe_overlap_weights(frames)
  mins <- vapply(supplied, function(m) min(m[m > 0]), numeric(1))
  expect_true(all(mins >= 1))

  view <- as.data.frame(frames)
  weights <- stats::weights(as_svydesign(frames, estimator = "expected"))
  # 1 / (1 + 1) for a certainty unit of both frames, 1 / 0.5 for a unit of b
  # only.
  expect_equal(unname(weights[view$in_a]), rep(0.5, sum(view$in_a)))
  expect_equal(unname(weights[!view$in_a]), rep(2, sum(!view$in_a)))

  # The result if the probabilities were passed to survey instead.
  probabilities <- lapply(names(frames), function(nm) {
    frame_component_overlaps(frames, nm)
  })
  misread <- survey::multiframe(
    lapply(names(frames), function(nm) as_svydesign(frames[[nm]])),
    probabilities,
    estimator = "expected"
  )
  expect_false(isTRUE(all.equal(
    unname(stats::weights(misread)),
    unname(weights)
  )))
})

test_that("the expected estimator is accepted for three frames in the replicate export", {
  skip_if_not_installed("survey")
  population <- overlap_population()
  population$in_c <- rep(c(TRUE, FALSE, TRUE), times = c(15, 25, 20))
  population$pi_c <- ifelse(population$in_c, 12 / 35, 0)

  frames <- stack_frames(
    a = overlap_component("in_a", 10, 1, population),
    b = overlap_component("in_b", 20, 2, population),
    c = overlap_component("in_c", 12, 3, population),
    membership = c(a = "in_a", b = "in_b", c = "in_c"),
    key = id,
    overlaps = declared_overlaps(
      a = "pi_a",
      b = "pi_b",
      c = "pi_c",
      scale = "probabilities"
    )
  )

  combined <- as_svrepdesign(
    frames,
    estimator = "expected",
    type = "bootstrap",
    replicates = 30
  )
  view <- as.data.frame(frames)
  by_hand <- 1 /
    (view$in_a *
      overlap_pi_a +
      view$in_b * overlap_pi_b +
      view$in_c * (12 / 35))

  expect_equal(unname(stats::weights(combined, "sampling")), by_hand)
  expect_equal(
    unname(coef(survey::svytotal(~y, combined))),
    sum(by_hand * view$y)
  )
})

## Validators

test_that("an own-frame value must equal the value given by the weight", {
  skip_if_not_installed("survey")
  # The own-frame overlap is the one samplyr computed itself.
  population <- overlap_population()
  population$pi_a <- ifelse(population$in_a, 0.9, 0)

  expect_error(
    overlap_fixture(population),
    regexp = "0\\.9",
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a declared scale is not checked against the values", {
  # Values on the wrong scale fail the range check and are never reinterpreted.
  expect_error(
    overlap_fixture(
      overlaps = declared_overlaps(a = "pi_a", b = "pi_b", scale = "weights")
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    overlap_fixture(
      overlaps = declared_overlaps(
        a = "w_a",
        b = "w_b",
        scale = "probabilities"
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("the range rule is checked on cross-frame columns too", {
  # Called directly, because stack_frames() runs the own-frame check first.
  member <- c(TRUE, TRUE, FALSE)
  ok <- function(value, scale) {
    check_overlap_column(value, member, scale, "a", "b", "col")
  }
  bad <- function(value, scale) {
    expect_error(
      check_overlap_column(value, member, scale, "a", "b", "col"),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }

  expect_null(ok(c(0.25, 1, 0), "probabilities"))
  bad(c(0.25, 1.0001, 0), "probabilities")
  bad(c(0.25, -0.1, 0), "probabilities")
  bad(c(0.25, NA, 0), "probabilities")

  expect_null(ok(c(4, 1, 0), "weights"))
  bad(c(4, 0.999, 0), "weights")
  bad(c(4, NA, 0), "weights")

  # A member with probability 0 in the frame, on either scale.
  expect_null(ok(c(0.25, 0, 0), "probabilities"))
  expect_null(ok(c(4, Inf, 0), "weights"))

  # Outside the frame, only zero or NA.
  expect_null(ok(c(0.25, 1, NA), "probabilities"))
  bad(c(0.25, 1, 0.3), "probabilities")

  # A character column also fails the range rule, so the message is checked.
  expect_error(
    check_overlap_column(
      c("a", "b", "c"),
      member,
      "probabilities",
      "a",
      "b",
      "col"
    ),
    regexp = "must be numeric",
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a probability outside (0, 1] for a member is rejected", {
  population <- overlap_population()
  population$pi_b[population$in_b][1:3] <- 1.4
  expect_error(
    overlap_fixture(population),
    class = "samplyr_error_stack_frames_overlaps"
  )

  zeroed <- overlap_population()
  zeroed$pi_b[zeroed$in_b][1:3] <- 0
  expect_error(
    overlap_fixture(zeroed),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a non-member cannot have a probability", {
  population <- overlap_population()
  population$pi_b[!population$in_b] <- 0.3
  expect_error(
    overlap_fixture(population),
    class = "samplyr_error_stack_frames_overlaps"
  )

  # NA also states that the quantity does not exist.
  missing <- overlap_population()
  missing$pi_b[!missing$in_b] <- NA_real_
  expect_s3_class(overlap_fixture(missing), "frame_stack")
})

test_that("every component must contain every overlap column", {
  population <- overlap_population()
  partial <- overlap_component("in_b", 20, 2, population)
  partial <- dplyr::select(partial, -"pi_a")

  expect_error(
    stack_frames(
      a = overlap_component("in_a", 10, 1, population),
      b = partial,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = declared_overlaps(
        a = "pi_a",
        b = "pi_b",
        scale = "probabilities"
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("declared_overlaps(), its names and its columns are checked", {
  population <- overlap_population()
  components <- list(
    a = overlap_component("in_a", 10, 1, population),
    b = overlap_component("in_b", 20, 2, population)
  )
  stack <- function(overlaps) {
    stack_frames(
      a = components$a,
      b = components$b,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = overlaps
    )
  }

  expect_error(
    stack(list(a = "pi_a", b = "pi_b")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(c(a = "pi_a", b = "pi_b")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(declared_overlaps(a = "pi_a", scale = "probabilities")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(declared_overlaps(a = "pi_a", c = "pi_b", scale = "probabilities")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(declared_overlaps(a = "pi_a", b = "pi_a", scale = "probabilities")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(declared_overlaps("pi_a", "pi_b", scale = "probabilities")),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a spec is a value, so it can be built before the call", {
  # It contains strings and a scale, not a masked column, so it is a value.
  spec <- declared_overlaps(a = "pi_a", b = "pi_b", scale = "probabilities")
  expect_s3_class(spec, "samplyr_overlap_spec")
  expect_identical(spec$scale, "probabilities")
  expect_identical(spec$cols, c(a = "pi_a", b = "pi_b"))
  expect_identical(
    declared_overlaps(a = "w_a", b = "w_b", scale = "weights")$scale,
    "weights"
  )

  frames <- overlap_fixture(overlaps = spec)
  expect_identical(attr(frames, "overlaps")$cols, c(a = "pi_a", b = "pi_b"))

  expect_identical(
    capture.output(print(spec)),
    c("Declared overlaps (probabilities)", "", "a  pi_a", "b  pi_b")
  )
  registers <- exante_overlaps(
    list(a = data.frame(id = 1:3), b = data.frame(id = 2:4)),
    by = c(key = "id"),
    allow_approximate = TRUE
  )
  expect_identical(
    capture.output(print(registers)),
    c(
      "Ex-ante overlaps (2 registers)",
      "",
      "frames         a, b",
      "by             key = id",
      "approximation  allowed"
    )
  )
})

test_that("a spec is stored in frame order, not the order it was written", {
  frames <- overlap_fixture(
    overlaps = declared_overlaps(
      b = "pi_b",
      a = "pi_a",
      scale = "probabilities"
    )
  )
  expect_identical(attr(frames, "overlaps")$cols, c(a = "pi_a", b = "pi_b"))
})

test_that("a misspelled overlaps argument is named", {
  expect_error(
    stack_frames(
      a = overlap_component("in_a", 10, 1),
      b = overlap_component("in_b", 20, 2),
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlap = declared_overlaps(
        a = "pi_a",
        b = "pi_b",
        scale = "probabilities"
      )
    ),
    regexp = "Did you mean",
    class = "samplyr_error_stack_frames_input"
  )
})

## Errors at export

test_that("the expected estimator requires overlaps", {
  skip_if_not_installed("survey")
  frames <- stack_frames(
    a = overlap_component("in_a", 10, 1),
    b = overlap_component("in_b", 20, 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )

  expect_error(
    as_svydesign(frames, estimator = "expected"),
    class = "samplyr_error_survey_multiframe_overlaps"
  )
  expect_error(
    as_svrepdesign(frames, estimator = "expected"),
    class = "samplyr_error_survey_multiframe_overlaps"
  )
})

test_that("theta is rejected for the expected estimator, not ignored", {
  skip_if_not_installed("survey")
  frames <- overlap_fixture()
  expect_error(
    as_svydesign(frames, estimator = "expected", theta = 0.4),
    class = "samplyr_error_survey_multiframe_theta"
  )
  expect_error(
    as_svrepdesign(frames, estimator = "expected", theta = 0.4),
    class = "samplyr_error_survey_multiframe_theta"
  )
})

test_that("overlaps have no effect on the constant estimator", {
  skip_if_not_installed("survey")
  frames <- overlap_fixture()
  bare <- stack_frames(
    a = frames[["a"]],
    b = frames[["b"]],
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )

  expect_equal(
    coef(survey::svytotal(~y, as_svydesign(frames))),
    coef(survey::svytotal(~y, as_svydesign(bare)))
  )
})

## A shared-weight component

test_that("a shared weight is rejected as an inclusion probability", {
  skip_if_not_installed("survey")
  dwellings <- data.frame(dwelling_id = 1:20)
  source_sample <- sampling_design() |>
    draw(n = 8) |>
    execute(dwellings, seed = 11)

  people <- data.frame(
    person_id = 1:20,
    dwelling_id = 1:20,
    y = as.numeric(1:20),
    in_reached = TRUE,
    in_list = rep(c(TRUE, FALSE), times = 10)
  )
  people$pi_reached <- 8 / 20
  people$pi_list <- ifelse(people$in_list, 0.5, 0)
  links <- data.frame(dwelling_id = 1:20, person_id = 1:20)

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
    draw(n = 5) |>
    execute(people[people$in_list, , drop = FALSE], seed = 12)

  # Rejected where the values would be recorded ...
  expect_error(
    stack_frames(
      reached = shared,
      list = listed,
      membership = c(reached = "in_reached", list = "in_list"),
      key = person_id,
      overlaps = declared_overlaps(
        reached = "pi_reached",
        list = "pi_list",
        scale = "probabilities"
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )

  # ... and again at the estimator, with a message that identifies it.
  frames <- stack_frames(
    reached = shared,
    list = listed,
    membership = c(reached = "in_reached", list = "in_list"),
    key = person_id
  )
  expect_error(
    as_svrepdesign(frames, estimator = "expected"),
    regexp = "unbiasedness",
    class = "samplyr_error_survey_weight_contract"
  )
  # The constant estimator still accepts it.
  expect_s3_class(
    as_svrepdesign(frames, type = "bootstrap", replicates = 20),
    "svyrep.design"
  )
})

## One declaring constructor, with a required scale

test_that("declared_overlaps() requires the scale and matches it exactly", {
  expect_error(
    declared_overlaps(a = "pi_a", b = "pi_b"),
    regexp = "does not infer the scale from the values",
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    declared_overlaps(a = "pi_a", b = "pi_b", scale = "chances"),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    declared_overlaps(a = "pi_a", b = "pi_b", scale = c("weights", "weights")),
    class = "samplyr_error_stack_frames_overlaps"
  )

  # `scale` follows the dots, so it is matched by exact name only.
  expect_error(
    declared_overlaps(a = "pi_a", scal = "probabilities"),
    class = "samplyr_error_stack_frames_overlaps"
  )

  both <- lapply(c("probabilities", "weights"), function(s) {
    declared_overlaps(a = "x", b = "y", scale = s)
  })
  expect_identical(both[[1]]$scale, "probabilities")
  expect_identical(both[[2]]$scale, "weights")
  expect_identical(both[[1]]$cols, both[[2]]$cols)
  for (spec in both) {
    expect_s3_class(spec, "samplyr_overlap_spec")
  }
})

test_that("the two removed constructors are gone", {
  for (name in c("overlap_probabilities", "overlap_weights")) {
    expect_false(name %in% getNamespaceExports("samplyr"))
  }
  # The message that lists the accepted forms names the existing functions.
  bad <- tryCatch(
    overlap_fixture(
      overlaps = list(scale = "probabilities", cols = c(a = "pi_a"))
    ),
    error = identity
  )
  expect_match(conditionMessage(bad), "declared_overlaps()", fixed = TRUE)
  expect_match(conditionMessage(bad), "exante_overlaps()", fixed = TRUE)
  expect_no_match(conditionMessage(bad), "overlap_probabilities", fixed = TRUE)
})

## Declared overlaps of a frame in which a unit can be selected more than once

# Frame a contains units 1 to 6, with 3 selected without replacement, 0.5
# each. Frame b contains units 3 to 8, of total size 32, with 8 multinomial
# draws, so the expected hits of a unit are size / 4: 0.5, 0.5, 1, 2, 2, 2.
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

# `for_a` and `for_b` are the populations from which components a and b are
# drawn, so that one component can contain a value the other does not.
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
      execute(hits_overlap_registers(for_a)$a, seed = 2),
    b = sampling_design() |>
      draw(n = 8, method = "pps_multinomial", mos = size) |>
      execute(hits_overlap_registers(for_b)$b, seed = 4),
    membership = c(a = "in_a", b = "in_b"),
    key = pid,
    overlaps = declared_overlaps(a = cols[[1]], b = cols[[2]], scale = scale)
  )
}

# Oracle: closed form (rung 1). The record is normalized to the expected
# hits written in the population, whichever scale declared them.
test_that("a frame with repeated hits declares values past one", {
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
    # Both components contain a value above one for frame b.
    expect_gt(max(frame_component_overlaps(stack, "a")[, "b"]), 1)
    expect_gt(max(frame_component_overlaps(stack, "b")[, "b"]), 1)
  }
})

# Oracle: closed form (rung 1), a row of unit k weighs 1 / (e_ak + e_bk).
# The agreement with exante_overlaps() is an extra check (rung 5).
test_that("declared expected hits give the weights of exante_overlaps()", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  population <- hits_overlap_population()
  total <- population$e_a + population$e_b
  registers <- hits_overlap_registers()
  resolved <- stack_frames(
    a = sampling_design() |> draw(n = 3) |> execute(registers$a, seed = 2),
    b = sampling_design() |>
      draw(n = 8, method = "pps_multinomial", mos = size) |>
      execute(registers$b, seed = 4),
    membership = c(a = "in_a", b = "in_b"),
    key = pid,
    overlaps = exante_overlaps(frames = registers, by = c(pid = "pid"))
  )
  export <- function(stack) {
    as_svrepdesign(
      stack,
      estimator = "expected",
      replicates = 20
    )
  }
  reference <- export(resolved)
  for (scale in c("probabilities", "weights")) {
    declared <- export(hits_overlap_stack(scale = scale))
    expect_equal(
      as.numeric(weights(declared, "sampling")),
      1 / total[declared$variables$pid],
      tolerance = 1e-12,
      info = scale
    )
    expect_equal(
      as.numeric(weights(declared, "sampling")),
      as.numeric(weights(reference, "sampling")),
      tolerance = 1e-12,
      info = scale
    )
  }
})

test_that("the bound of a column follows the frame it describes", {
  # Component a, drawn without replacement, contains 2 for frame b.
  clean <- hits_overlap_stack()
  expect_identical(max(clean$a$e_b), 2)

  # Component b, drawn with repeated hits, has 1.6 for frame a, drawn without
  # replacement, and component a has 2 for frame b: one on each side.
  past_one <- hits_overlap_population()
  past_one$e_a[past_one$in_a] <- 1.6
  err <- expect_error(
    hits_overlap_stack(for_b = past_one),
    class = "samplyr_error_stack_frames_overlaps"
  )
  message <- cli::ansi_strip(conditionMessage(err))
  expect_match(message, "must be in `[0, 1]`", fixed = TRUE)
  expect_match(message, "e_a in \"b\"", fixed = TRUE)
  expect_match(message, "units in \"a\"", fixed = TRUE)

  # The same on the weight scale: 0.625 is no weight for frame a.
  light <- hits_overlap_population()
  light$w_a[light$in_a] <- 0.625
  err <- expect_error(
    hits_overlap_stack(for_b = light, scale = "weights"),
    class = "samplyr_error_stack_frames_overlaps"
  )
  message <- cli::ansi_strip(conditionMessage(err))
  expect_match(message, "must be at least 1", fixed = TRUE)
  expect_match(message, "w_a in \"b\"", fixed = TRUE)
})

test_that("stack_frames() checks expected hits and their reciprocals", {
  bad_values <- list(probabilities = c(-1, NA, Inf), weights = c(0, -1, NA))
  rule <- c(
    probabilities = "must be nonnegative and finite",
    weights = "must be positive, with a finite reciprocal"
  )
  checked <- character()
  for (scale in names(bad_values)) {
    col <- if (scale == "probabilities") "e_b" else "w_b"
    for (bad in bad_values[[scale]]) {
      # Component a contains the invalid value for its units that are in b.
      population <- hits_overlap_population()
      population[[col]][population$in_b] <- bad
      label <- paste(scale, bad)
      err <- expect_error(
        hits_overlap_stack(for_a = population, scale = scale),
        class = "samplyr_error_stack_frames_overlaps",
        info = label
      )
      message <- cli::ansi_strip(conditionMessage(err))
      expect_match(message, rule[[scale]], fixed = TRUE, info = label)
      expect_match(message, paste0(col, " in \"a\""), fixed = TRUE)
      checked <- c(checked, label)
    }
  }
  expect_setequal(
    checked,
    c(
      paste("probabilities", c(-1, NA, Inf)),
      paste("weights", c(0, -1, NA))
    )
  )
})

## Declared values checked across rows, zero probabilities and partial samples

test_that("every row of a unit must have the same value for a frame", {
  skip_if_not_installed("survey")
  # Oracle: closed form, two censuses and a sample of 2 of 4, so a unit
  # weighs 1 / (1 + 1 + 1/2) on each of its rows.
  population <- data.frame(
    id = 1:4,
    y = 1,
    in_a = TRUE,
    in_b = TRUE,
    in_c = TRUE,
    p_a = 1,
    p_b = 1,
    p_c = 0.5
  )
  census <- sampling_design() |> draw(frac = 1)
  a <- execute(census, population, seed = 1)
  b <- execute(census, population, seed = 2)
  c <- execute(sampling_design() |> draw(n = 2), population, seed = 3)
  stack <- function(b) {
    stack_frames(
      a = a,
      b = b,
      c = c,
      membership = c(a = "in_a", b = "in_b", c = "in_c"),
      key = id,
      overlaps = declared_overlaps(
        a = "p_a",
        b = "p_b",
        c = "p_c",
        scale = "probabilities"
      )
    )
  }
  design <- as_svrepdesign(
    stack(b),
    estimator = "expected",
    type = "bootstrap",
    replicates = 10
  )
  expect_equal(as.numeric(weights(design, "sampling")), rep(1 / 2.5, 10))

  # These units were not selected in frame c, and b gives another value for
  # them.
  missed <- !b$id %in% c$id
  expect_identical(sum(missed), 2L)
  b$p_c[missed] <- 0.75
  err <- expect_error(stack(b), class = "samplyr_error_stack_frames_overlaps")
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "p_c gives 2 rows a value for frame \"c\" that another row",
    fixed = TRUE
  )
})

test_that("the hits of a unit have the same value for a frame from which it was not selected", {
  population <- data.frame(id = 1:3, y = 1, in_a = TRUE, in_c = TRUE)
  a <- sampling_design() |>
    draw(n = 4, method = "srswr") |>
    execute(population, seed = 2)
  c <- sampling_design() |> draw(n = 1) |> execute(population, seed = 1)
  expect_identical(sum(a$id == 2L), 2L)
  expect_false(2L %in% c$id)
  a$e_a <- 4 / 3
  a$e_c <- 1 / 3
  c$e_a <- 4 / 3
  c$e_c <- 1 / 3
  stack <- function(a) {
    stack_frames(
      a = a,
      c = c,
      membership = c(a = "in_a", c = "in_c"),
      key = id,
      overlaps = declared_overlaps(
        a = "e_a",
        c = "e_c",
        scale = "probabilities"
      )
    )
  }
  expect_s3_class(stack(a), "frame_stack")
  a$e_c[which(a$id == 2L)[2]] <- 0.5
  expect_error(
    stack(a),
    regexp = "same value for a frame on every row",
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a member that cannot be selected in a frame has zero in both exports", {
  skip_if_not_installed("survey")
  # Oracle: closed form. Unit 1 has size zero in a, so it weighs 1 / (0 + 1)
  # in the census b, and every other row 1 / (2 / 3 + 1).
  population <- data.frame(
    id = 1:4,
    y = 1,
    size = c(0, 1, 1, 1),
    in_a = TRUE,
    in_b = TRUE,
    p_a = c(0, 2, 2, 2) / 3,
    p_b = 1
  )
  population$w_a <- 1 / population$p_a
  population$w_b <- 1
  a <- withCallingHandlers(
    sampling_design() |>
      draw(n = 2, method = "pps_multinomial", mos = size) |>
      execute(population, seed = 1),
    samplyr_warning_mos_zero = function(w) invokeRestart("muffleWarning")
  )
  b <- sampling_design() |> draw(frac = 1) |> execute(population, seed = 2)
  stack <- function(overlaps) {
    withCallingHandlers(
      stack_frames(
        a = a,
        b = b,
        membership = c(a = "in_a", b = "in_b"),
        key = id,
        overlaps = overlaps
      ),
      samplyr_warning_mos_zero = function(w) invokeRestart("muffleWarning")
    )
  }
  routes <- list(
    resolved = exante_overlaps(
      frames = list(a = population, b = population),
      by = c(id = "id")
    ),
    probabilities = declared_overlaps(
      a = "p_a",
      b = "p_b",
      scale = "probabilities"
    ),
    weights = declared_overlaps(a = "w_a", b = "w_b", scale = "weights")
  )
  for (nm in names(routes)) {
    design <- as_svrepdesign(
      stack(routes[[nm]]),
      estimator = "expected",
      type = "bootstrap",
      replicates = 10
    )
    ids <- design$variables$id
    expect_equal(
      as.numeric(weights(design, "sampling")),
      ifelse(ids == 1L, 1, 3 / 5),
      info = nm
    )
  }

  # The own-frame value of a selected row is never zero.
  a$p_a[1] <- 0
  expect_error(
    stack(routes$probabilities),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a partial sample is checked and computed on its executed stages", {
  # Oracle: closed form, 2 of 4 clusters of one unit, so 1 / 2 in a, before
  # the stage with replacement below it is drawn.
  population <- data.frame(
    id = 1:4,
    psu = 1:4,
    y = 1,
    in_a = TRUE,
    in_b = TRUE,
    p_a = 0.5,
    p_b = 1
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2, method = "srswr")
  a <- execute(design, population, stages = 1, seed = 1)
  b <- sampling_design() |> draw(frac = 1) |> execute(population, seed = 2)
  stack <- function(b, overlaps) {
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = overlaps
    )
  }
  resolved <- stack(
    b,
    exante_overlaps(
      frames = list(a = population, b = population),
      by = c(id = "id")
    )
  )
  overlaps <- attr(resolved, "overlaps")
  expect_identical(unname(overlaps$resolved$b[, "a"]), rep(0.5, 4))
  expect_identical(
    overlaps$expectation_kind,
    c(a = "inclusion_probability", b = "inclusion_probability")
  )

  # The stage with replacement is not drawn yet, so 2 is not a valid value in
  # a.
  b$p_a[!b$id %in% a$id] <- 2
  err <- expect_error(
    stack(b, declared_overlaps(a = "p_a", b = "p_b", scale = "probabilities")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "must be in `[0, 1]`",
    fixed = TRUE
  )
})

test_that("a replayed stack runs the same rule", {
  stack <- hits_overlap_stack()
  registers <- hits_overlap_registers()
  path <- withr::local_tempfile(fileext = ".json")
  write_design(stack, path, frame = registers)
  restored <- read_design(path)

  replayed <- replay_design(restored, frame = registers)
  expect_identical(as.data.frame(replayed), as.data.frame(stack))
  expect_gt(max(replayed$a$e_b), 1)

  past_one <- hits_overlap_population()
  past_one$e_a[past_one$in_a] <- 1.6
  altered <- registers
  altered$b$e_a <- past_one$e_a[past_one$in_b]
  expect_error(
    replay_design(restored, frame = altered, fingerprint = "ignore"),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a declared value of a frame with hits stays finite after conversion", {
  population <- data.frame(id = 1:4, y = 1, in_a = TRUE, in_b = TRUE)
  a <- sampling_design() |>
    draw(n = 4, method = "srswr") |>
    execute(population, seed = 1)
  b <- sampling_design() |> draw(frac = 1) |> execute(population, seed = 2)
  missed <- setdiff(population$id, a$id)
  expect_true(length(missed) > 0L)
  stack <- function(a, b, scale) {
    cols <- if (scale == "weights") c("w_a", "w_b") else c("e_a", "e_b")
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = declared_overlaps(a = cols[[1]], b = cols[[2]], scale = scale)
    )
  }
  a$w_a <- a$.weight
  a$w_b <- 1
  b$w_a <- 1
  b$w_b <- 1
  # 1 / 1e-310 overflows, which would give the row a weight of zero.
  b$w_a[b$id == missed[[1]]] <- 1e-310
  expect_error(
    stack(a, b, "weights"),
    regexp = "with a finite reciprocal",
    class = "samplyr_error_stack_frames_overlaps"
  )
  # A weight of Inf, a probability of zero, is still a value.
  b$w_a[b$id == missed[[1]]] <- Inf
  expect_s3_class(stack(a, b, "weights"), "frame_stack")

  # Two finite expected hits, in two frames that did not select the unit,
  # whose sum overflows.
  population$in_c <- TRUE
  a$in_c <- TRUE
  b$in_c <- TRUE
  c <- sampling_design() |>
    draw(n = 4, method = "srswr") |>
    execute(population, seed = 4)
  both_missed <- setdiff(missed, c$id)
  expect_true(length(both_missed) > 0L)
  for (x in c("a", "b", "c")) {
    component <- get(x)
    component$e_a <- if (x == "a") 1 / component$.weight else 1
    component$e_b <- 1
    component$e_c <- if (x == "c") 1 / component$.weight else 1
    assign(x, component)
  }
  b$e_a[b$id == both_missed[[1]]] <- 1.5e308
  b$e_c[b$id == both_missed[[1]]] <- 1.5e308
  err <- expect_error(
    stack_frames(
      a = a,
      b = b,
      c = c,
      membership = c(a = "in_a", b = "in_b", c = "in_c"),
      key = id,
      overlaps = declared_overlaps(
        a = "e_a",
        b = "e_b",
        c = "e_c",
        scale = "probabilities"
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_match(
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
    "must sum to a positive, finite number",
    fixed = TRUE
  )
})

## Registers checked against the frame each component was drawn from

# Frame a contains ids 1 to 4 with sizes 1 to 4, frame b the same units. A
# draw of two by size gives probabilities 0.2 to 0.8, and b is a census.
register_check_stack <- function(
  register_a,
  method = "pps_brewer",
  digest = "summary"
) {
  frame <- data.frame(id = 1:4, a = TRUE, b = TRUE, size = 1:4, y = 10^(0:3))
  a <- execute(
    sampling_design() |> draw(n = 2, method = method, mos = size),
    frame,
    seed = 1,
    frame_digest = digest
  )
  b <- execute(
    sampling_design() |> draw(frac = 1),
    frame,
    seed = 2
  )
  stack_frames(
    a = a,
    b = b,
    membership = c(a = "a", b = "b"),
    key = id,
    overlaps = exante_overlaps(
      list(a = register_a(frame, a), b = frame),
      by = c(id = "id")
    )
  )
}

test_that("a register changed on unselected units is rejected", {
  # New sizes of two units not selected in a keep the weights of the own-frame
  # check and change the probabilities of the expected estimator.
  changed <- function(frame, a) {
    frame$size[!frame$id %in% a$id] <- c(0.25, 1.75)
    frame
  }
  expect_error(
    register_check_stack(changed),
    "first-order values differ",
    class = "samplyr_error_register_mismatch"
  )
})

test_that("a register in another row order or with more columns warns and keeps its values", {
  # Row order leaves first-order probabilities unchanged, even when systematic,
  # but the register cannot be tied to the frame, so it is reported unverified.
  reference <- attr(register_check_stack(function(frame, a) frame), "overlaps")
  reached <- character(0)
  for (method in c("pps_brewer", "pps_systematic")) {
    same <- expect_no_warning(
      register_check_stack(function(frame, a) frame, method),
      class = "samplyr_warning_register_unverified"
    )
    for (edit in list(
      function(frame, a) frame[c(3, 1, 4, 2), ],
      function(frame, a) transform(frame, note = "extra")
    )) {
      expect_warning(
        stack <- register_check_stack(edit, method),
        class = "samplyr_warning_register_unverified"
      )
      expect_equal(
        attr(stack, "overlaps")$resolved,
        attr(same, "overlaps")$resolved
      )
      reached <- c(reached, method)
    }
  }
  expect_identical(reached, rep(c("pps_brewer", "pps_systematic"), each = 2))
  expect_false(is.null(reference$resolved))
})

## Sizes or keys swapped between units a did not select keep the multiset of
## sizes and the selected units' weights, and gave a wrong expected total
## with only a warning. Both exports now reject the expected estimator on any
## register not checked unit by unit, because no check distinguishes such a
## swap from a reordered frame.
test_that("the expected estimator rejects a register not checked unit by unit", {
  skip_if_not_installed("survey")
  edits <- list(
    sizes = function(frame, a) {
      others <- !frame$id %in% a$id
      frame$size[others] <- rev(frame$size[others])
      frame
    },
    keys = function(frame, a) {
      others <- !frame$id %in% a$id
      frame$id[others] <- rev(frame$id[others])
      frame
    },
    reordered = function(frame, a) frame[c(3, 1, 4, 2), ],
    extended = function(frame, a) transform(frame, note = "extra")
  )
  replicate_total <- function(stack, estimator) {
    rep <- suppressWarnings(
      as_svrepdesign(
        stack,
        estimator = estimator,
        type = "rwyb",
        replicates = 30
      ),
      classes = "samplyr_warning_rwyb_pps_approximation"
    )
    unname(coef(survey::svytotal(~y, rep)))
  }
  intact <- expect_no_warning(
    register_check_stack(function(frame, a) frame),
    class = "samplyr_warning_register_unverified"
  )
  expect_equal(
    replicate_total(intact, "expected"),
    695.674603,
    tolerance = 1e-8
  )
  for (edit in names(edits)) {
    expect_warning(
      stack <- register_check_stack(edits[[edit]]),
      class = "samplyr_warning_register_unverified",
      label = edit
    )
    err <- expect_error(
      replicate_total(stack, "expected"),
      class = "samplyr_error_register_unverified",
      label = edit
    )
    expect_match(
      gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
      "The register of \"a\" is not the frame used by `execute()`",
      fixed = TRUE
    )
    # The other estimators use no probability of a unit not selected.
    expect_equal(
      replicate_total(stack, "constant"),
      replicate_total(intact, "constant"),
      label = edit
    )
  }
  poisson <- suppressWarnings(
    register_check_stack(
      edits$sizes,
      method = "pps_poisson"
    ),
    classes = "samplyr_warning_register_unverified"
  )
  expect_error(
    as_svydesign(poisson, estimator = "expected"),
    class = "samplyr_error_register_unverified"
  )
})

## A stack saved before the register status was kept lacks it, and the
## expected estimator used its swapped probabilities without a condition.
test_that("computed overlaps with no record of the register check are rejected", {
  skip_if_not_installed("survey")
  intact <- register_check_stack(function(frame, a) frame)
  strip <- function(stack, frames) {
    overlaps <- attr(stack, "overlaps")
    overlaps$register_status <- overlaps$register_status[
      setdiff(names(overlaps$register_status), frames)
    ]
    if (length(overlaps$register_status) == 0L) {
      overlaps["register_status"] <- list(NULL)
    }
    attr(stack, "overlaps") <- overlaps
    stack
  }
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(strip(intact, c("a", "b")), path)
  for (case in list(
    list(stack = readRDS(path), named = "\"a\" and \"b\""),
    list(stack = strip(intact, "b"), named = "\"b\"")
  )) {
    err <- expect_error(
      as_svrepdesign(
        case$stack,
        estimator = "expected",
        type = "rwyb",
        replicates = 10
      ),
      class = "samplyr_error_register_unverified"
    )
    expect_match(
      gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
      paste("no record of the register check for", case$named),
      fixed = TRUE
    )
  }
  # The intact stack keeps its status and its estimate.
  expect_identical(
    attr(intact, "overlaps")$register_status,
    c(a = "exact", b = "exact")
  )
  expect_no_error(suppressWarnings(
    as_svrepdesign(
      intact,
      estimator = "expected",
      type = "rwyb",
      replicates = 10
    ),
    classes = "samplyr_warning_rwyb_pps_approximation"
  ))
})

test_that("a register of a design that uses no frame column passes the expected estimator", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:4, a = TRUE, b = TRUE, y = 10^(0:3))
  stack_of <- function(register) {
    a <- execute(
      sampling_design() |> draw(n = 2),
      frame,
      seed = 1
    )
    b <- execute(
      sampling_design() |> draw(frac = 1),
      frame,
      seed = 2
    )
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "a", b = "b"),
      key = id,
      overlaps = exante_overlaps(
        list(a = register, b = frame),
        by = c(id = "id")
      )
    )
  }
  total <- function(stack) {
    unname(coef(survey::svytotal(
      ~y,
      as_svydesign(stack, estimator = "expected")
    )))
  }
  expect_equal(total(stack_of(frame[c(3, 1, 4, 2), ])), total(stack_of(frame)))
})

test_that("a component without a frame digest warns, and the expected estimator rejects it", {
  skip_if_not_installed("survey")
  expect_warning(
    stack <- register_check_stack(function(frame, a) frame, digest = "none"),
    class = "samplyr_warning_register_unverified"
  )
  err <- expect_error(
    as_svrepdesign(
      stack,
      estimator = "expected",
      type = "rwyb",
      replicates = 10
    ),
    class = "samplyr_error_register_unverified"
  )
  expect_match(
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
    "declare them together with `declared_overlaps()`",
    fixed = TRUE
  )
})

test_that("register units with probability 0 in every frame are counted and printed", {
  # Unit 1 is in frame a only, with size zero, so its probabilities sum to 0.
  # Units 2 to 6 have a positive probability in some frame.
  frame <- data.frame(
    id = 1:6,
    a = 1:6 <= 4,
    b = 1:6 >= 3,
    size = c(0, 1, 2, 1, 1, 1),
    y = 1:6
  )
  register_a <- frame[frame$a, ]
  register_b <- frame[frame$b, ]
  stack_with <- function(reg_a) {
    stack_frames(
      a = suppressWarnings(
        suppressMessages(
          execute(
            sampling_design() |> draw(n = 2, method = "pps_brewer", mos = size),
            reg_a,
            seed = 1
          ),
          classes = "samplyr_message_certainty_selected"
        ),
        classes = "samplyr_warning_mos_zero"
      ),
      b = execute(
        sampling_design() |> draw(n = 2),
        register_b,
        seed = 2
      ),
      membership = c(a = "a", b = "b"),
      key = id,
      overlaps = exante_overlaps(
        list(a = reg_a, b = register_b),
        by = c(id = "id")
      )
    )
  }
  stack <- suppressWarnings(
    stack_with(register_a),
    classes = "samplyr_warning_mos_zero"
  )
  expect_identical(attr(stack, "overlaps")$n_uncovered, 1L)
  expect_match(
    paste(capture.output(print(stack)), collapse = "\n"),
    "\nuncovered  1 register unit with probability 0 in every frame",
    fixed = TRUE
  )

  covered <- transform(register_a, size = c(1, 1, 2, 1))
  stack <- stack_with(covered)
  expect_identical(attr(stack, "overlaps")$n_uncovered, 0L)
  expect_no_match(
    paste(capture.output(print(stack)), collapse = "\n"),
    "uncovered",
    fixed = TRUE
  )
})
