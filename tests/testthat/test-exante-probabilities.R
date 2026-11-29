## Probabilities resolved from a design, without drawing

# The oracle is the execution engine: `.weight` is exactly 1 / pi for the
# selected units, so unit-by-unit agreement checks allocation, chance method,
# certainty handling and multistage compounding at once.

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

# Every selected unit's resolved probability against the weight execution gave
# it, plus the promise that the resolver returns the whole register.
expect_matches_execution <- function(
  design,
  register = exante_register(),
  seed = 1
) {
  resolved <- exante_probabilities(design, register, key = uid)
  sample <- execute(design, register, seed = seed)

  expect_identical(nrow(resolved), nrow(register))
  expect_identical(resolved$uid, register$uid)
  expect_equal(
    resolved$probability[match(sample$uid, resolved$uid)],
    1 / sample$.weight
  )
  resolved
}

## Agreement with execution

test_that("equal-probability designs resolve exactly", {
  expect_matches_execution(sampling_design() |> draw(n = 15))
  expect_matches_execution(
    sampling_design() |> draw(n = 10, method = "systematic")
  )
  expect_matches_execution(
    sampling_design() |> draw(frac = 0.3, method = "bernoulli")
  )
})

test_that("a key of several columns names each unit by all of them", {
  # EA numbers restart in each region, so a unit is a region and an EA.
  frame <- data.frame(
    region = rep(c("N", "S"), each = 6),
    ea = rep(1:6, 2),
    size = rep(c(3, 5, 8), 4)
  )
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 2, method = "pps_brewer", mos = size)
  got <- exante_probabilities(design, frame, key = c(region, ea))
  expect_named(got, c("region", "ea", "probability", "probability_quality"))
  expect_identical(got[c("region", "ea")], tibble::as_tibble(frame[1:2]))
  frame$unit <- paste(frame$region, frame$ea)
  expect_identical(
    got$probability,
    exante_probabilities(design, frame, key = unit)$probability
  )

  expect_error(
    exante_probabilities(design, frame, key = ea),
    "repeats 6 values",
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_probabilities(design, frame, key = c(region, region)),
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_probabilities(design, frame, key = c(region, zone)),
    "zone",
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_probabilities(design, frame, key = c(region, ea + 1)),
    class = "samplyr_error_exante_key"
  )
})

test_that("stratified designs resolve through their allocation", {
  proportional <- expect_matches_execution(
    sampling_design() |>
      stratify_by(st, alloc = "proportional") |>
      draw(n = 20)
  )
  expect_equal(unique(proportional$probability), 20 / 60)

  named <- expect_matches_execution(
    sampling_design() |> stratify_by(st) |> draw(n = c(x = 8, y = 5))
  )
  register <- exante_register()
  expect_equal(unique(named$probability[register$st == "x"]), 8 / 30)
  expect_equal(unique(named$probability[register$st == "y"]), 5 / 30)
})

test_that("unequal-probability designs resolve exactly", {
  # The digest stores a varying element chance as quantile bins, not a vector.
  design <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = size)
  register <- exante_register()

  expect_identical(
    frame_summary(design, register)$storage,
    "quantiles"
  )
  expect_identical(nrow(frame_summary(design, register, detail = "unit")), 0L)

  resolved <- expect_matches_execution(design)
  expect_gt(length(unique(resolved$probability)), 1)
  # Brewer honours the target size exactly, so the chances sum to n.
  expect_equal(sum(resolved$probability), 12)

  expect_matches_execution(
    sampling_design() |> draw(n = 12, method = "pps_poisson", mos = size)
  )
})

test_that("certainty units resolve to one", {
  resolved <- expect_matches_execution(
    sampling_design() |>
      draw(n = 12, method = "pps_brewer", mos = size, certainty_size = 7)
  )
  register <- exante_register()
  expect_true(all(resolved$probability[register$size >= 7] == 1))
  expect_true(all(resolved$probability[register$size < 7] < 1))
})

test_that("a multistage design resolves as the product of its stages", {
  register <- exante_register()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_brewer", mos = eapop) |>
    add_stage() |>
    draw(n = 2)

  resolved <- expect_matches_execution(design, register)

  # Stage 2 takes 2 of the 5 rows of any cluster, so each row gets pi * 0.4.
  by_cluster <- split(resolved$probability, register$ea)
  expect_true(all(vapply(
    by_cluster,
    function(p) {
      length(unique(p)) == 1L
    },
    logical(1)
  )))

  first_stage <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_brewer", mos = eapop)
  clusters <- exante_probabilities(
    first_stage,
    register[!duplicated(register$ea), , drop = FALSE],
    key = ea
  )
  expect_equal(
    vapply(by_cluster, function(p) p[[1]], numeric(1))[clusters$ea],
    stats::setNames(clusters$probability * 0.4, clusters$ea)
  )
})

test_that("a stratified second stage resolves too", {
  register <- exante_register()
  register$block <- rep(c("a", "b"), length.out = nrow(register))
  expect_matches_execution(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 5, method = "pps_brewer", mos = eapop) |>
      add_stage() |>
      stratify_by(block) |>
      draw(n = 1),
    register
  )
})

test_that("no random numbers are drawn", {
  register <- exante_register()
  design <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = size)

  set.seed(99)
  before <- .Random.seed
  resolved <- exante_probabilities(design, register, key = uid)
  expect_identical(.Random.seed, before)

  set.seed(1)
  expect_identical(exante_probabilities(design, register, key = uid), resolved)
})

## Refusals

test_that("a with-replacement stage has no probability to resolve", {
  register <- exante_register()
  for (method in c(
    "srswr",
    "pps_multinomial",
    "pps_chromy",
    "pps_systematic_mr"
  )) {
    # srswr ignores `mos` with a warning.
    design <- suppressWarnings(
      sampling_design() |> draw(n = 10, method = method, mos = size)
    )
    expect_error(
      exante_probabilities(design, register, key = uid),
      class = "samplyr_error_exante_unsupported"
    )
  }
  expect_error(
    exante_probabilities(
      sampling_design() |> draw(n = 10, method = "srswr"),
      register,
      key = uid
    ),
    regexp = "expected number of hits"
  )
})

test_that("an incomplete design is refused", {
  expect_error(
    exante_probabilities(
      sampling_design() |> stratify_by(st),
      exante_register(),
      key = uid
    ),
    class = "samplyr_error_exante_unsupported"
  )
  expect_error(
    exante_probabilities("not a design", exante_register(), key = uid),
    class = "samplyr_error_exante_unsupported"
  )
})

test_that("one register per stage is refused", {
  # The probability compounds along the rows of a single register.
  register <- exante_register()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)

  expect_error(
    exante_probabilities(
      design,
      list(register[!duplicated(register$ea), ], register),
      key = uid
    ),
    class = "samplyr_error_exante_unsupported"
  )
})

test_that("the key must be a column, unique, and complete", {
  register <- exante_register()
  design <- sampling_design() |> draw(n = 10)

  expect_error(
    exante_probabilities(design, register, key = person_id),
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_probabilities(design, register, key = "uid"),
    class = "samplyr_error_exante_key"
  )
  missing <- expect_error(
    exante_probabilities(design, register),
    class = "samplyr_error_exante_key"
  )
  expect_match(conditionMessage(missing), "one row per unit", fixed = TRUE)
  expect_no_match(conditionMessage(missing), "two frames", fixed = TRUE)

  repeated <- register
  repeated$uid[[2]] <- repeated$uid[[1]]
  expect_error(
    exante_probabilities(design, repeated, key = uid),
    class = "samplyr_error_exante_key"
  )

  missing <- register
  missing$uid[[3]] <- NA_integer_
  expect_error(
    exante_probabilities(design, missing, key = uid),
    class = "samplyr_error_exante_key"
  )
})

## exante_overlaps()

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

test_that("resolving a stack gives what stating the same numbers gives", {
  skip_if_not_installed("survey")
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  pi_a <- exante_probabilities(
    sampling_design() |> draw(n = 10, method = "pps_brewer", mos = size),
    register_a,
    key = person_id
  )
  pi_b <- exante_probabilities(
    sampling_design() |> draw(n = 20),
    register_b,
    key = person_id
  )
  stated <- population
  stated$pi_a <- ifelse(
    stated$in_a,
    pi_a$probability[match(stated$person_id, pi_a$person_id)],
    0
  )
  stated$pi_b <- ifelse(
    stated$in_b,
    pi_b$probability[match(stated$person_id, pi_b$person_id)],
    0
  )

  by_column <- stack_frames(
    a = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size) |>
      execute(stated[stated$in_a, , drop = FALSE], seed = 1),
    b = sampling_design() |>
      draw(n = 20) |>
      execute(stated[stated$in_b, , drop = FALSE], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = person_id,
    overlaps = declared_overlaps(
      a = "pi_a",
      b = "pi_b",
      scale = "probabilities"
    )
  )

  expect_equal(
    frame_component_overlaps(exante_stack(population), "a"),
    frame_component_overlaps(by_column, "a")
  )
  # Frame a is drawn with pps_brewer, which the linearized stack refuses.
  replicated <- function(frames) {
    coef(survey::svytotal(
      ~y,
      suppressWarnings(as_svrepdesign(
        frames,
        estimator = "expected",
        type = "subbootstrap",
        replicates = 10
      ))
    ))
  }
  expect_equal(replicated(exante_stack(population)), replicated(by_column))
})

test_that("the resolved chances are stored, and read by both routes", {
  skip_if_not_installed("survey")
  frames <- exante_stack()
  record <- attr(frames, "overlaps")

  expect_identical(record$scale, "probabilities")
  expect_null(record$cols)
  expect_identical(names(record$resolved), c("a", "b"))

  matrix <- frame_component_overlaps(frames, "a")
  expect_identical(colnames(matrix), c("a", "b"))
  expect_true(all(matrix[, "a"] > 0))
  expect_identical(matrix[, "b"] == 0, !frames[["a"]]$in_b)

  # A unit's own-frame chance is what its design weight says it was.
  expect_equal(matrix[, "a"], 1 / frames[["a"]]$.weight)

  # A PPS frame moves the whole stack onto a type its own design supports,
  # and the linearized stack refuses it.
  expect_error(
    as_svydesign(frames, estimator = "expected"),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  shares <- frame_component_overlaps(frames, "a")
  expect_equal(
    unname(coef(survey::svytotal(
      ~y,
      suppressWarnings(as_svrepdesign(
        frames,
        estimator = "expected",
        type = "subbootstrap",
        replicates = 40
      ))
    ))),
    sum(frames[["a"]]$y / rowSums(shares)) +
      sum(frames[["b"]]$y / rowSums(frame_component_overlaps(frames, "b")))
  )
})

test_that("a register that is not what the design drew from is caught", {
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  # Same units, different sizes: only the diagonal can catch it.
  altered <- register_a
  altered$size <- rev(altered$size)

  expect_error(
    stack_frames(
      a = sampling_design() |>
        draw(n = 10, method = "pps_brewer", mos = size) |>
        execute(register_a, seed = 1),
      b = sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2),
      membership = c(a = "in_a", b = "in_b"),
      key = person_id,
      overlaps = exante_overlaps(
        frames = list(a = altered, b = register_b),
        by = c(person_id = "person_id")
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack_frames(
      a = sampling_design() |>
        draw(n = 10, method = "pps_brewer", mos = size) |>
        execute(register_a, seed = 1),
      b = sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2),
      membership = c(a = "in_a", b = "in_b"),
      key = person_id,
      overlaps = exante_overlaps(
        frames = list(a = altered, b = register_b),
        by = c(person_id = "person_id")
      )
    ),
    regexp = "selection that happened"
  )
})

test_that("a member missing from another frame's register is refused", {
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  err <- expect_error(
    stack_frames(
      a = sampling_design() |>
        draw(n = 10, method = "pps_brewer", mos = size) |>
        execute(register_a, seed = 1),
      b = sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2),
      membership = c(a = "in_a", b = "in_b"),
      key = person_id,
      overlaps = exante_overlaps(
        # Drops the overlap, so frame-a units also in b have no chance there.
        frames = list(
          a = register_a,
          b = register_b[register_b$person_id > 40, ]
        ),
        by = c(person_id = "person_id")
      )
    ),
    regexp = "not in its register"
  )
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "units of \"a\" belong to \"b\" and are not in",
    fixed = TRUE
  )
})

test_that("the marker checks its own arguments", {
  register <- data.frame(person_id = 1:10)

  bad <- function(...) {
    expect_error(
      exante_overlaps(...),
      class = "samplyr_error_stack_frames_overlaps"
    )
  }
  bad(frames = register, by = c(person_id = "person_id"))
  bad(frames = list(register), by = c(person_id = "person_id"))
  bad(frames = list(a = register), by = "person_id")
  bad(frames = list(a = register), by = c(a = "x", a = "y"))
  bad(frames = list(a = register), by = c(a = "x", "y"))

  spec <- exante_overlaps(
    frames = list(a = register, b = register),
    by = c(person_id = "person_id")
  )
  expect_s3_class(spec, "samplyr_exante_overlap_spec")
  expect_output(print(spec), "2 registers")
})

test_that("the registers must match the frames, and carry the key", {
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  components <- list(
    a = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size) |>
      execute(register_a, seed = 1),
    b = sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2)
  )
  stack <- function(overlaps) {
    stack_frames(
      a = components$a,
      b = components$b,
      membership = c(a = "in_a", b = "in_b"),
      key = person_id,
      overlaps = overlaps
    )
  }

  expect_error(
    stack(exante_overlaps(
      list(a = register_a),
      by = c(person_id = "person_id")
    )),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(exante_overlaps(
      list(a = register_a, c = register_b),
      by = c(person_id = "person_id")
    )),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    stack(exante_overlaps(
      list(a = register_a, b = register_b),
      by = c(missing_id = "person_id")
    )),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a compound key joins the registers on every column", {
  population <- exante_stack_population()
  # The registers number people within a block of ten.
  population$block <- (population$person_id - 1L) %/% 10L
  population$person <- (population$person_id - 1L) %% 10L
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  # The registers spell the column the stack calls person differently.
  register_a$within <- register_a$person
  register_b$within <- register_b$person
  a <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = size) |>
    execute(register_a, seed = 1)
  b <- sampling_design() |> draw(n = 20) |> execute(register_b, seed = 2)
  compound <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = c(block, person),
    overlaps = exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(block = "block", person = "within")
    )
  )
  expect_identical(
    attr(compound, "overlaps")$resolved,
    attr(exante_stack(), "overlaps")$resolved
  )
  expect_error(
    exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(block = "block", person = NA)
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("print says the chances were resolved rather than declared", {
  output <- capture.output(print(exante_stack()))
  expect_true(any(grepl("resolved from the registers", output)))
})

test_that("a pool the design cannot resolve is refused with its stage", {
  frame <- data.frame(id = 1:4, size = 100)
  design <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50)
  for (attempt in list(
    function() exante_probabilities(design, frame, key = id),
    function() frame_summary(design, frame)
  )) {
    err <- tryCatch(attempt(), error = identity)
    expect_s3_class(err, "samplyr_error_exante_unsupported")
    expect_match(conditionMessage(err), "Stage 1", fixed = TRUE)
    expect_match(conditionMessage(err), "certainty overflow", fixed = TRUE)
  }
})

## A frame execution refuses has no ex-ante probabilities

test_that("ex-ante resolution refuses the frame values execution refuses", {
  frame <- data.frame(
    id = 1:4,
    g = c("a", NA, "b", "a"),
    mos = c(1, 2, NA, 4),
    prn = c(0.1, 0.2, 1.5, 0.4)
  )
  designs <- list(
    missing_stratum = sampling_design() |> stratify_by(g) |> draw(n = 1),
    missing_mos = sampling_design() |>
      draw(n = 1, method = "pps_brewer", mos = mos),
    prn_out_of_range = sampling_design() |>
      draw(n = 1, method = "pps_poisson", mos = id, prn = prn)
  )
  for (nm in names(designs)) {
    d <- designs[[nm]]
    expect_error(
      execute(d, frame, seed = 1),
      class = "samplyr_error_frame_invalid",
      info = nm
    )
    expect_error(
      exante_probabilities(d, frame, key = id),
      class = "samplyr_error_frame_invalid",
      info = nm
    )
    expect_error(
      exante_digest(d, frame),
      class = "samplyr_error_frame_invalid",
      info = nm
    )
    expect_error(
      frame_summary(d, frame),
      class = "samplyr_error_frame_invalid",
      info = nm
    )
  }
})

test_that("a later stage's missing values are refused over the whole register", {
  frame <- data.frame(
    psu = rep(1:4, each = 3),
    id = 1:12,
    h = c(rep("a", 9), "b", NA, "b")
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(h) |>
    draw(n = 1)
  # Every unit needs a chance, including those under PSUs a draw may skip.
  expect_error(
    exante_probabilities(design, frame, key = id),
    class = "samplyr_error_frame_invalid"
  )
})
