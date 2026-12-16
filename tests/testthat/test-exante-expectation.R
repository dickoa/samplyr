## Expected values computed from a design, without drawing

# The oracle is the execution engine: `.weight` is exactly 1 / pi for the
# selected units, so unit-by-unit agreement checks allocation, the method,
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

# The computed probability of every selected unit against its weight from
# execute(), and a check that the whole register is returned.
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

## Agreement with execution

test_that("exact values for equal-probability designs", {
  expect_matches_execution(sampling_design() |> draw(n = 15))
  expect_matches_execution(
    sampling_design() |> draw(n = 10, method = "systematic")
  )
  expect_matches_execution(
    sampling_design() |> draw(frac = 0.3, method = "bernoulli")
  )
})

test_that("a key of several columns identifies each unit by all of them", {
  # EA numbers restart in each region, so a unit is a region and an EA.
  frame <- data.frame(
    region = rep(c("N", "S"), each = 6),
    ea = rep(1:6, 2),
    size = rep(c(3, 5, 8), 4)
  )
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 2, method = "pps_brewer", mos = size)
  got <- exante_expectation(design, frame, key = c(region, ea))
  expect_named(
    got,
    c(
      "region",
      "ea",
      "expectation",
      "expectation_kind",
      "expectation_quality"
    )
  )
  expect_identical(got$expectation_kind, rep("inclusion_probability", 12))
  expect_identical(got[c("region", "ea")], tibble::as_tibble(frame[1:2]))
  frame$unit <- paste(frame$region, frame$ea)
  expect_identical(
    got$expectation,
    exante_expectation(design, frame, key = unit)$expectation
  )

  expect_error(
    exante_expectation(design, frame, key = ea),
    "has 6 repeated values",
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_expectation(design, frame, key = c(region, region)),
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_expectation(design, frame, key = c(region, zone)),
    "zone",
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_expectation(design, frame, key = c(region, ea + 1)),
    class = "samplyr_error_exante_key"
  )
})

test_that("values from the allocation for stratified designs", {
  proportional <- expect_matches_execution(
    sampling_design() |>
      stratify_by(st, alloc = "proportional") |>
      draw(n = 20)
  )
  expect_equal(unique(proportional$expectation), 20 / 60)

  named <- expect_matches_execution(
    sampling_design() |> stratify_by(st) |> draw(n = c(x = 8, y = 5))
  )
  register <- exante_register()
  expect_equal(unique(named$expectation[register$st == "x"]), 8 / 30)
  expect_equal(unique(named$expectation[register$st == "y"]), 5 / 30)
})

test_that("exact values for unequal-probability designs", {
  # The digest stores varying element probabilities as quantile bins, not a
  # vector.
  design <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = size)
  register <- exante_register()

  expect_identical(
    frame_summary(design, register)$storage,
    "quantiles"
  )
  expect_identical(nrow(frame_summary(design, register, detail = "unit")), 0L)

  resolved <- expect_matches_execution(design)
  expect_gt(length(unique(resolved$expectation)), 1)
  # Brewer keeps the target size exactly, so the probabilities sum to n.
  expect_equal(sum(resolved$expectation), 12)

  expect_matches_execution(
    sampling_design() |> draw(n = 12, method = "pps_poisson", mos = size)
  )
})

test_that("certainty units have value 1", {
  resolved <- expect_matches_execution(
    sampling_design() |>
      draw(n = 12, method = "pps_brewer", mos = size, certainty_size = 7)
  )
  register <- exante_register()
  expect_true(all(resolved$expectation[register$size >= 7] == 1))
  expect_true(all(resolved$expectation[register$size < 7] < 1))
})

test_that("the value of a multistage design is the product over its stages", {
  register <- exante_register()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_brewer", mos = eapop) |>
    add_stage() |>
    draw(n = 2)

  resolved <- expect_matches_execution(design, register)

  # Stage 2 selects 2 of the 5 rows of each cluster, so each row has pi * 0.4.
  by_cluster <- split(resolved$expectation, register$ea)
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
  clusters <- exante_expectation(
    first_stage,
    register[!duplicated(register$ea), , drop = FALSE],
    key = ea
  )
  expect_equal(
    vapply(by_cluster, function(p) p[[1]], numeric(1))[clusters$ea],
    stats::setNames(clusters$expectation * 0.4, clusters$ea)
  )
})

test_that("a stratified second stage is computed too", {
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
  resolved <- exante_expectation(design, register, key = uid)
  expect_identical(.Random.seed, before)

  set.seed(1)
  expect_identical(exante_expectation(design, register, key = uid), resolved)
})

## Designs that can select a unit more than once

# Dyadic sizes with a dyadic total, so that every expected value below is
# exact on any platform. Units 6 to 8 have more than one expected hit
# whenever the sample size is above four.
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

# A first stage of blocks by `first`, then a stage of units by `second`.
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

test_that("the fixture sums exactly", {
  size <- hits_frame()$size
  expect_identical(sum(size), Reduce(`+`, size))
  expect_identical(sum(size), 64)
})

# Oracle: closed form (rung 1). n draws with replacement from N equal units
# give each unit n / N expected hits.
test_that("srswr gives n / N, with n below and above the population size", {
  frame <- hits_frame()
  for (n in c(2, 12)) {
    got <- exante_expectation(
      sampling_design() |> draw(n = n, method = "srswr"),
      frame,
      key = id
    )
    expect_identical(got$expectation, rep(n / 8, 8))
    expect_identical(got$expectation_kind, rep("expected_hits", 8))
    expect_identical(got$expectation_quality, rep("exact", 8))
  }
})

# Oracle: closed form (rung 1). Every method here has n * size / sum(size)
# expected hits, the multinomial by n independent draws and the others by
# construction of the method.
test_that("PPS methods with repeated hits give n * size / total", {
  frame <- hits_frame()
  expected <- 8 * frame$size / sum(frame$size)
  expect_gt(max(expected), 1)
  checked <- character()
  for (method in pps_hit_methods) {
    got <- exante_expectation(
      sampling_design() |> draw(n = 8, method = method, mos = size),
      frame,
      key = id
    )
    expect_identical(got$expectation, expected, info = method)
    expect_identical(got$expectation_kind, rep("expected_hits", 8))
    checked <- c(checked, method)
  }
  expect_setequal(checked, pps_hit_methods)
})

# Oracle: closed form (rung 1), stratum by stratum. An equal allocation of 8
# gives each stratum 4, so a unit has 4 * size / (stratum total).
test_that("a stratified design with repeated hits is computed within strata", {
  frame <- hits_frame()
  expected <- 4 * frame$size / ave(frame$size, frame$half, FUN = sum)
  expect_gt(max(expected[frame$half == "a"]), 1)
  expect_gt(max(expected[frame$half == "b"]), 1)
  for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    design <- sampling_design() |>
      stratify_by(half, alloc = "equal") |>
      draw(n = 8, method = method, mos = size)
    got <- exante_expectation(design, frame, key = id)
    expect_equal(got$expectation, expected, tolerance = 1e-12, info = method)
  }
})

# Oracle: closed form (rung 1). The three units of size 16 are selected once
# each, and the remaining draw selects among the others in proportion to size.
test_that("a certainty rule on a design with repeated hits gives 1", {
  frame <- hits_frame()
  rest <- frame$size < 16
  expected <- ifelse(rest, frame$size / sum(frame$size[rest]), 1)
  for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    design <- sampling_design() |>
      draw(n = 4, method = method, mos = size, certainty_size = 16)
    got <- exante_expectation(design, frame, key = id)
    expect_identical(got$expectation, expected, info = method)
    expect_identical(sum(got$expectation), 4)
  }
})

# Oracle: closed form (rung 1). One block of two, then 6 draws with
# replacement among its 4 units: 1 / 2 times 6 / 4.
test_that("a stage with repeated hits below a stage without replacement is computed", {
  frame <- hits_frame()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 6, method = "srswr")
  got <- exante_expectation(design, frame, key = id)
  expect_identical(got$expectation, rep(0.75, 8))
  expect_identical(got$expectation_kind, rep("expected_hits", 8))
})

test_that("a unit of size zero has no expected hit", {
  frame <- hits_frame()
  frame$size[1:2] <- c(0, 2)
  expect_identical(sum(frame$size), 64)
  for (method in pps_hit_methods) {
    design <- sampling_design() |> draw(n = 8, method = method, mos = size)
    got <- suppressWarnings(
      exante_expectation(design, frame, key = id),
      classes = "samplyr_warning_mos_zero"
    )
    expect_identical(got$expectation, 8 * frame$size / 64, info = method)
    expect_identical(got$expectation[[1]], 0)
  }
})

## Stages below a stage that can select a unit more than once

test_that("the block sizes of the fixture are those of its units", {
  frame <- hits_frame()
  expect_identical(
    frame$block_size,
    ave(frame$size, frame$block, FUN = sum)
  )
})

# Oracle: closed form (rung 1). Each hit of a block has a separate draw of
# units, so the expected rows of a unit are (expected hits of its block) times
# (its expected hits in one draw of the block), by linearity.
test_that("a stage without replacement below a stage with repeated hits is computed", {
  frame <- hits_frame()
  block_hits <- 4 * frame$block_size / 64
  expect_identical(unique(block_hits), c(0.5, 3.5))
  checked <- character()
  for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    got <- exante_expectation(
      two_stage_hits(method, 4, "srswor", 2),
      frame,
      key = id
    )
    expect_identical(got$expectation, block_hits * 2 / 4, info = method)
    expect_identical(got$expectation_kind, rep("expected_hits", 8))
    checked <- c(checked, method)
  }
  expect_setequal(
    checked,
    c("pps_multinomial", "pps_chromy", "pps_systematic_mr")
  )

  # Four draws from two blocks, then 2 of 4 units per hit.
  equal <- exante_expectation(
    two_stage_hits("srswr", 4, "srswor", 2),
    frame,
    key = id
  )
  expect_identical(equal$expectation, rep(4 / 2 * 2 / 4, 8))

  # One unit per hit by PPS: the block sizes cancel.
  brewer <- exante_expectation(
    two_stage_hits("pps_multinomial", 4, "pps_brewer", 1),
    frame,
    key = id
  )
  expect_identical(brewer$expectation, 4 * frame$size / 64)
})

# Oracle: closed form (rung 1), repeated hits at both stages.
test_that("repeated hits at two stages compound", {
  frame <- hits_frame()
  got <- exante_expectation(
    two_stage_hits("pps_multinomial", 4, "pps_multinomial", 2),
    frame,
    key = id
  )
  expect_identical(got$expectation, 4 * 2 * frame$size / 64)
  expect_identical(max(got$expectation), 2)

  equal <- exante_expectation(
    two_stage_hits("srswr", 4, "srswr", 3),
    frame,
    key = id
  )
  expect_identical(equal$expectation, rep(4 / 2 * 3 / 4, 8))
})

# Oracle: closed form (rung 1), three stages written out from the frame.
test_that("three stages compound with repeated hits at any of them", {
  frame <- hits_frame()
  three <- function(first, n_first, second, n_second, third, n_third) {
    sampling_design() |>
      add_stage() |>
      cluster_by(block) |>
      draw(n = n_first, method = first) |>
      add_stage() |>
      cluster_by(pair) |>
      draw(n = n_second, method = second) |>
      add_stage() |>
      draw(n = n_third, method = third)
  }
  # Blocks: 4 draws of 2. Pairs: 1 of 2. Units: 3 draws of 2.
  top <- exante_expectation(
    three("srswr", 4, "srswor", 1, "srswr", 3),
    frame,
    key = id
  )
  expect_identical(top$expectation, rep((4 / 2) * (1 / 2) * (3 / 2), 8))
  # Blocks: 1 of 2. Pairs: 3 draws of 2. Units: 1 of 2.
  middle <- exante_expectation(
    three("srswor", 1, "srswr", 3, "srswor", 1),
    frame,
    key = id
  )
  expect_identical(middle$expectation, rep((1 / 2) * (3 / 2) * (1 / 2), 8))
  expect_identical(middle$expectation_kind, rep("expected_hits", 8))
})

# Oracle: Monte Carlo against the closed form (rung 3). That execute() makes
# a separate draw for each hit of a block is a claim about the engine, which
# the closed form alone does not check. Ten seeds of 100 executions, and a band
# fixed in advance: the mean relative error over the 16 units stays under
# 0.10. A stage dropped from the product, or hits sharing one draw, is off
# by a factor on every unit.
test_that("executions realize the expectation below repeated hits", {
  skip_if_slow()
  frame <- data.frame(
    id = 1:16,
    block = rep(c("p", "q", "r", "s"), each = 4),
    block_size = rep(c(8, 8, 16, 32), each = 4)
  )
  cases <- list(
    "pps_multinomial then srswor" = c("pps_multinomial", "srswor"),
    "pps_chromy then srswor" = c("pps_chromy", "srswor"),
    "pps_systematic_mr then srswor" = c("pps_systematic_mr", "srswor"),
    "srswr then srswr" = c("srswr", "srswr")
  )
  checked <- character()
  for (label in names(cases)) {
    design <- two_stage_hits(cases[[label]][[1]], 4, cases[[label]][[2]], 2)
    resolved <- exante_expectation(design, frame, key = id)$expectation
    expect_equal(sum(resolved), 8, info = label)
    rows <- numeric(16)
    hit_twice <- FALSE
    for (seed in 1:10) {
      set.seed(seed)
      for (r in 1:100) {
        sample <- execute(design, frame)
        rows <- rows + tabulate(sample$id, 16)
        # Two rows per hit, so more than two rows is a block hit again.
        hit_twice <- hit_twice || any(table(sample$block) > 2)
      }
    }
    expect_true(hit_twice, info = label)
    error <- mean(abs(rows / 1000 - resolved) / resolved)
    expect_lt(error, 0.10, label = paste(label, "mean relative error"))
    checked <- c(checked, label)
  }
  expect_setequal(checked, names(cases))
})

## Invariants over the methods and the places where stages combine

# No oracle: properties that hold for every method. The agreement with the
# weights of an executed sample is another route through the same allocation
# code (rung 5), an extra check in addition to the closed forms above.
test_that("computed values keep their invariants on every case", {
  frame <- hits_frame()
  one_stage <- function(method) {
    if (method %in% c("srswr", "srswor")) {
      sampling_design() |> draw(n = 6, method = method)
    } else {
      sampling_design() |> draw(n = 6, method = method, mos = size)
    }
  }
  cases <- list()
  for (method in c("srswr", pps_hit_methods)) {
    cases[[paste(method, "one stage")]] <- list(
      design = one_stage(method),
      total = 6,
      kind = "expected_hits"
    )
  }
  for (method in c("srswr", "pps_multinomial", "pps_chromy")) {
    cases[[paste(method, "strata")]] <- list(
      design = if (method == "srswr") {
        sampling_design() |>
          stratify_by(half, alloc = "equal") |>
          draw(n = 8, method = method)
      } else {
        sampling_design() |>
          stratify_by(half, alloc = "equal") |>
          draw(n = 8, method = method, mos = size)
      },
      total = 8,
      kind = "expected_hits"
    )
  }
  for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    cases[[paste(method, "certainty")]] <- list(
      design = sampling_design() |>
        draw(n = 4, method = method, mos = size, certainty_size = 16),
      total = 4,
      kind = "expected_hits"
    )
    cases[[paste(method, "below a stage without replacement")]] <- list(
      design = sampling_design() |>
        add_stage() |>
        cluster_by(block) |>
        draw(n = 1) |>
        add_stage() |>
        draw(n = 3, method = method, mos = size),
      total = 3,
      kind = "expected_hits"
    )
  }
  for (method in c(
    "srswr",
    "pps_multinomial",
    "pps_chromy",
    "pps_systematic_mr"
  )) {
    cases[[paste(method, "above a stage without replacement")]] <- list(
      design = two_stage_hits(method, 4, "srswor", 2),
      total = 8,
      kind = "expected_hits"
    )
  }
  cases[["repeated hits at both stages"]] <- list(
    design = two_stage_hits("pps_chromy", 4, "pps_multinomial", 2),
    total = 8,
    kind = "expected_hits"
  )
  cases[["three stages"]] <- list(
    design = sampling_design() |>
      add_stage() |>
      cluster_by(block) |>
      draw(n = 4, method = "pps_multinomial", mos = block_size) |>
      add_stage() |>
      cluster_by(pair) |>
      draw(n = 1) |>
      add_stage() |>
      draw(n = 3, method = "srswr"),
    total = 12,
    kind = "expected_hits"
  )
  # The value of a stage with a reserve is the probability of the whole list.
  cases[["reserve below repeated hits"]] <- list(
    design = two_stage_hits("pps_multinomial", 4, "srswor", 2, reserve = 1),
    total = 12,
    kind = "expected_hits"
  )
  cases[["random size below repeated hits"]] <- list(
    design = sampling_design() |>
      add_stage() |>
      cluster_by(block) |>
      draw(n = 4, method = "pps_multinomial", mos = block_size) |>
      add_stage() |>
      draw(frac = 0.5, method = "bernoulli"),
    total = 8,
    kind = "expected_hits",
    random_size = TRUE
  )
  for (method in c("srswor", "pps_brewer")) {
    cases[[paste(method, "one stage")]] <- list(
      design = if (method == "srswor") {
        one_stage(method)
      } else {
        sampling_design() |> draw(n = 2, method = method, mos = size)
      },
      total = if (method == "srswor") 6 else 2,
      kind = "inclusion_probability"
    )
  }

  shuffled <- frame[c(5, 2, 8, 1, 7, 3, 6, 4), ]
  checked <- character()
  above_one <- character()
  for (label in names(cases)) {
    case <- cases[[label]]
    set.seed(11)
    before <- .Random.seed
    got <- exante_expectation(case$design, frame, key = id)
    expect_identical(.Random.seed, before, info = label)

    e <- got$expectation
    expect_identical(got$id, frame$id, info = label)
    expect_true(all(is.finite(e) & e >= 0), info = label)
    expect_equal(sum(e), case$total, tolerance = 1e-12, info = label)
    expect_identical(unique(got$expectation_kind), case$kind, info = label)
    if (case$kind == "inclusion_probability") {
      expect_true(all(e <= 1), info = label)
    } else if (any(e > 1)) {
      above_one <- c(above_one, label)
    }

    reordered <- exante_expectation(case$design, shuffled, key = id)
    expect_equal(
      reordered$expectation[match(frame$id, reordered$id)],
      e,
      tolerance = 1e-12,
      info = label
    )

    sample <- execute(case$design, frame, seed = 3)
    if (!isTRUE(case$random_size)) {
      expect_identical(nrow(sample), as.integer(case$total), info = label)
    }
    expect_equal(
      1 / sample$.weight,
      e[match(sample$id, frame$id)],
      tolerance = 1e-12,
      info = label
    )
    checked <- c(checked, label)
  }
  expect_setequal(
    checked,
    c(
      paste(c("srswr", pps_hit_methods, "srswor", "pps_brewer"), "one stage"),
      paste(c("srswr", "pps_multinomial", "pps_chromy"), "strata"),
      paste(
        c("pps_multinomial", "pps_chromy", "pps_systematic_mr"),
        "certainty"
      ),
      paste(
        c("pps_multinomial", "pps_chromy", "pps_systematic_mr"),
        "below a stage without replacement"
      ),
      paste(
        c("srswr", "pps_multinomial", "pps_chromy", "pps_systematic_mr"),
        "above a stage without replacement"
      ),
      "repeated hits at both stages",
      "three stages",
      "reserve below repeated hits",
      "random size below repeated hits"
    )
  )
  # The sweep must reach values above one to test them.
  expect_true(all(paste(pps_hit_methods, "one stage") %in% above_one))
})

## Entry points

test_that("a design with repeated hits gives the same values regardless of how it was built", {
  frame <- hits_frame()
  built <- sampling_design() |>
    draw(n = 8, method = "pps_chromy", mos = size)
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  write_design(built, path)
  routes <- list(
    verbs = built,
    file = read_design(path),
    sample = get_design(execute(built, frame, seed = 1))
  )
  expected <- 8 * frame$size / sum(frame$size)
  for (route in names(routes)) {
    got <- exante_expectation(routes[[route]], frame, key = id)
    expect_identical(got$expectation, expected, info = route)
    expect_identical(unique(got$expectation_kind), "expected_hits")
    compared <- compare_designs(
      built,
      routes[[route]],
      frame,
      key = id,
      level = "expectations"
    )
    expect_identical(compared$verdict, "agree", info = route)
    expect_identical(
      compared$expectation_kind,
      c(x = "expected_hits", y = "expected_hits")
    )
  }
})

test_that("a registered method with repeated hits follows its declared tier", {
  on.exit(sondage::unregister_method("hits_exact"), add = TRUE)
  on.exit(sondage::unregister_method("hits_approx"), add = TRUE)
  sample_fn <- function(pik, n = NULL, prn = NULL, ...) {
    n <- as.integer(round(sum(pik)))
    sample.int(length(pik), n, replace = TRUE, prob = pik)
  }
  frame <- hits_frame()
  expected <- 8 * frame$size / sum(frame$size)
  for (tier in c("exact", "approximate")) {
    name <- if (tier == "exact") "hits_exact" else "hits_approx"
    sondage::register_method(
      name,
      type = "wr",
      sample_fn = sample_fn,
      probabilities = tier
    )
    design <- sampling_design() |>
      draw(n = 8, method = paste0("pps_", name), mos = size)
    if (tier == "approximate") {
      expect_error(
        exante_expectation(design, frame, key = id),
        class = "samplyr_error_exante_approximate"
      )
    }
    got <- exante_expectation(
      design,
      frame,
      key = id,
      allow_approximate = tier == "approximate"
    )
    expect_identical(got$expectation, expected, info = tier)
    expect_identical(unique(got$expectation_kind), "expected_hits")
    expect_identical(unique(got$expectation_quality), tier)
  }
})

## Errors

test_that("a design rejected by execute() for its stages is rejected here too", {
  frame <- hits_frame()
  design <- two_stage_hits("cube_wr", 4, "srswor", 2)
  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    exante_expectation(design, frame, key = id),
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("the pool preview points to exante_expectation() for unit values", {
  design <- two_stage_hits("pps_multinomial", 4, "srswor", 2)
  err <- expect_error(
    frame_summary(design, hits_frame()),
    class = "samplyr_error_exante_unsupported"
  )
  expect_match(conditionMessage(err), "exante_expectation", fixed = TRUE)
})

test_that("an incomplete design is rejected", {
  expect_error(
    exante_expectation(
      sampling_design() |> stratify_by(st),
      exante_register(),
      key = uid
    ),
    class = "samplyr_error_exante_unsupported"
  )
  expect_error(
    exante_expectation("not a design", exante_register(), key = uid),
    class = "samplyr_error_exante_unsupported"
  )
})

test_that("one register per stage is rejected", {
  # The probability compounds along the rows of a single register.
  register <- exante_register()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)

  expect_error(
    exante_expectation(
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
    exante_expectation(design, register, key = person_id),
    class = "samplyr_error_exante_key"
  )
  expect_error(
    exante_expectation(design, register, key = "uid"),
    class = "samplyr_error_exante_key"
  )
  missing <- expect_error(
    exante_expectation(design, register),
    class = "samplyr_error_exante_key"
  )
  expect_match(conditionMessage(missing), "one row per unit", fixed = TRUE)
  expect_no_match(conditionMessage(missing), "two frames", fixed = TRUE)

  repeated <- register
  repeated$uid[[2]] <- repeated$uid[[1]]
  expect_error(
    exante_expectation(design, repeated, key = uid),
    class = "samplyr_error_exante_key"
  )

  missing <- register
  missing$uid[[3]] <- NA_integer_
  expect_error(
    exante_expectation(design, missing, key = uid),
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

test_that("computed overlaps give the same stack as the same values declared", {
  skip_if_not_installed("survey")
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  pi_a <- exante_expectation(
    sampling_design() |> draw(n = 10, method = "pps_brewer", mos = size),
    register_a,
    key = person_id
  )
  pi_b <- exante_expectation(
    sampling_design() |> draw(n = 20),
    register_b,
    key = person_id
  )
  stated <- population
  stated$pi_a <- ifelse(
    stated$in_a,
    pi_a$expectation[match(stated$person_id, pi_a$person_id)],
    0
  )
  stated$pi_b <- ifelse(
    stated$in_b,
    pi_b$expectation[match(stated$person_id, pi_b$person_id)],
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
  # Frame a is drawn with pps_brewer, which as_svydesign() rejects for a stack.
  replicated <- function(frames) {
    coef(survey::svytotal(
      ~y,
      suppressWarnings(
        as_svrepdesign(
          frames,
          estimator = "expected",
          type = "subbootstrap",
          replicates = 10
        ),
        classes = "samplyr_warning_replicate_wr_first_stage"
      )
    ))
  }
  expect_equal(replicated(exante_stack(population)), replicated(by_column))
})

test_that("the computed values are stored and read by both routes", {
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

  # The own-frame value of a unit equals 1 / .weight.
  expect_equal(matrix[, "a"], 1 / frames[["a"]]$.weight)

  # With a PPS frame, as_svydesign() rejects the stack, and as_svrepdesign()
  # exports it with a replicate type that supports the design.
  expect_error(
    as_svydesign(frames, estimator = "expected"),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  shares <- frame_component_overlaps(frames, "a")
  expect_equal(
    unname(coef(survey::svytotal(
      ~y,
      suppressWarnings(
        as_svrepdesign(
          frames,
          estimator = "expected",
          type = "subbootstrap",
          replicates = 40
        ),
        classes = "samplyr_warning_replicate_wr_first_stage"
      )
    ))),
    sum(frames[["a"]]$y / rowSums(shares)) +
      sum(frames[["b"]]$y / rowSums(frame_component_overlaps(frames, "b")))
  )
})

test_that("a register that differs from the frame used by execute() is detected", {
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  # Same units, different sizes: only the own-frame check detects it.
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
    regexp = "must equal `1 / .weight`",
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("a member missing from another frame's register is rejected", {
  population <- exante_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]

  # Drops the overlap, so units of frame a also in b have no value there.
  truncated <- function(digest) {
    stack_frames(
      a = sampling_design() |>
        draw(n = 10, method = "pps_brewer", mos = size) |>
        execute(register_a, seed = 1),
      b = sampling_design() |>
        draw(n = 20) |>
        execute(register_b, seed = 2, frame_digest = digest),
      membership = c(a = "in_a", b = "in_b"),
      key = person_id,
      overlaps = exante_overlaps(
        frames = list(
          a = register_a,
          b = register_b[register_b$person_id > 40, ]
        ),
        by = c(person_id = "person_id")
      )
    )
  }
  # The frame digest of b records its row count, which is checked first.
  expect_error(
    truncated("summary"),
    "It has 20 rows",
    class = "samplyr_error_register_mismatch"
  )
  err <- expect_error(
    suppressWarnings(
      truncated("none"),
      classes = "samplyr_warning_register_unverified"
    ),
    regexp = "must list every member of that frame",
    class = "samplyr_error_stack_frames_overlaps"
  )
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "have units flagged as members of \"b\" in in_b and missing from the register of \"b\"",
    fixed = TRUE
  )
})

# Frame b contains the same four units under separate ids, in reverse order.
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

test_that("the registers are joined on the stack's key and nothing else", {
  # Oracle: closed form, 5 * size / 10 hits in b, a census in a.
  stack <- local_id_stack(c(id = "id"))
  a_rows <- as.data.frame(stack$a)
  expect_equal(
    unname(attr(stack, "overlaps")$resolved$a),
    cbind(1, a_rows$size / 2)
  )
  # Joined on a frame-local id, every unit would get the value of another.
  err <- expect_error(
    local_id_stack(c(local = "local")),
    class = "samplyr_error_stack_frames_overlaps"
  )
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "The key is id, and the names of `by` are local",
    fixed = TRUE
  )
})

test_that("a register key of an incompatible type is rejected with its column", {
  registers <- local_id_registers()
  registers$b$id <- as.character(registers$b$id)
  stack <- function() {
    stack_frames(
      a = sampling_design() |> draw(frac = 1) |> execute(registers$a, seed = 1),
      b = sampling_design() |>
        draw(n = 5, method = "pps_multinomial", mos = size) |>
        execute(local_id_registers()$b, seed = 2),
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = exante_overlaps(frames = registers, by = c(id = "id"))
    )
  }
  err <- expect_error(stack(), class = "samplyr_error_stack_frames_overlaps")
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "id is <character> in the register, and id is <integer> in the stack",
    fixed = TRUE
  )
})

test_that("a unit listed in a register must be flagged a member there", {
  registers <- list(
    a = data.frame(
      id = 1:4,
      y = 1,
      in_a = TRUE,
      in_b = c(FALSE, TRUE, TRUE, TRUE)
    ),
    b = data.frame(
      id = 1:4,
      y = 1,
      size = c(0, 1, 1, 2),
      in_a = TRUE,
      in_b = TRUE
    )
  )
  a <- sampling_design() |> draw(frac = 1) |> execute(registers$a, seed = 1)
  expect_warning(
    b <- sampling_design() |>
      draw(n = 2, method = "pps_multinomial", mos = size) |>
      execute(registers$b, seed = 4),
    class = "samplyr_warning_mos_zero"
  )
  stack <- function(a, registers) {
    withCallingHandlers(
      stack_frames(
        a = a,
        b = b,
        membership = c(a = "in_a", b = "in_b"),
        key = id,
        overlaps = exante_overlaps(frames = registers, by = c(id = "id"))
      ),
      samplyr_warning_mos_zero = function(w) invokeRestart("muffleWarning")
    )
  }
  # Unit 1 is in the register of b, so a flag FALSE for b is rejected.
  err <- expect_error(
    stack(a, registers),
    class = "samplyr_error_stack_frames_overlaps"
  )
  msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(
    msg,
    "1 row of \"a\" has a unit not flagged as a member of \"b\" in in_b and listed in the register of \"b\"",
    fixed = TRUE
  )
  # Oracle: closed form, 2 * size / 4 hits. A listed member of size zero has
  # probability zero, and is accepted.
  a$in_b <- TRUE
  registers$a$in_b <- TRUE
  resolved <- attr(stack(a, registers), "overlaps")$resolved$a
  expect_equal(unname(resolved[, "b"]), c(0, 1, 1, 2)[a$id] / 2)
})

test_that("an own-frame value is checked relative to its size", {
  # Oracle: closed form, Poisson PPS gives 2 * size / sum(size).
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
  chance <- 2 * register_a$size / sum(register_a$size)
  resolved <- attr(
    stack(exante_overlaps(
      list(a = register_a, b = register_b),
      by = c(id = "id")
    )),
    "overlaps"
  )$resolved$a
  expect_equal(unname(resolved[, "a"]), chance[a$id], tolerance = 1e-12)

  # A zero probability would give the rare unit an infinite weight. The digest
  # check rejects it first, and the own-frame check does without a digest.
  wrong <- transform(register_a, size = c(0, 1, 1))
  wrong_spec <- exante_overlaps(
    list(a = wrong, b = register_b),
    by = c(id = "id")
  )
  expect_error(
    stack(wrong_spec),
    class = "samplyr_error_register_mismatch"
  )
  bare <- sampling_design() |>
    draw(n = 2, method = "pps_poisson", mos = size, prn = u) |>
    execute(register_a, seed = 1, frame_digest = "none")
  expect_error(
    suppressWarnings(
      stack(wrong_spec, component = bare),
      classes = "samplyr_warning_register_unverified"
    ),
    regexp = "must equal `1 / .weight`",
    class = "samplyr_error_stack_frames_overlaps"
  )

  # A declared own-frame value at half the rare probability is rejected too.
  a$p_a <- chance[a$id]
  a$p_b <- as.numeric(a$in_b)
  b$p_a <- chance[b$id]
  b$p_b <- 1
  declared <- declared_overlaps(a = "p_a", b = "p_b", scale = "probabilities")
  expect_s3_class(stack(declared, a), "frame_stack")
  a$p_a[a$id == 1] <- chance[[1]] / 2
  expect_error(
    stack(declared, a),
    regexp = "frame that selected it must",
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("exante_overlaps() checks its arguments", {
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
  # Two key columns read from one register column.
  bad(frames = list(a = register), by = c(a = "x", b = "x"))
  # A frame named twice, or not at all.
  err <- expect_error(
    exante_overlaps(
      frames = list(a = register, a = register, b = register),
      by = c(person_id = "person_id")
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_match(
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
    "The name \"a\" is given to more than one register",
    fixed = TRUE
  )
  bad(
    frames = stats::setNames(list(register, register), c("a", NA)),
    by = c(person_id = "person_id")
  )

  spec <- exante_overlaps(
    frames = list(a = register, b = register),
    by = c(person_id = "person_id")
  )
  expect_s3_class(spec, "samplyr_exante_overlap_spec")
  expect_output(print(spec), "2 registers")
})

test_that("a key of a class with a specific missing value is checked by value", {
  skip_if_not_installed("bit64")
  design <- sampling_design() |> draw(n = 2)
  missing_key <- data.frame(id = bit64::as.integer64(c(1, NA, 3, 4)))
  expect_error(
    exante_expectation(design, missing_key, key = id),
    regexp = "missing value on 1 row",
    class = "samplyr_error_exante_key"
  )
  expect_error(
    compare_designs(design, design, missing_key, key = id),
    class = "samplyr_error_exante_key"
  )
  repeated_key <- data.frame(id = bit64::as.integer64(c(1, 1, 3, 4)))
  expect_error(
    exante_expectation(design, repeated_key, key = id),
    regexp = "has 1 repeated value",
    class = "samplyr_error_exante_key"
  )
  # Oracle: closed form, 2 of 4.
  known <- data.frame(id = bit64::as.integer64(1:4))
  expect_identical(
    exante_expectation(design, known, key = id)$expectation,
    rep(0.5, 4)
  )
})

test_that("the registers must match the frames and contain the key", {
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
  # The registers name the column `person` of the stack differently.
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
  reordered <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = c(block, person),
    overlaps = exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(person = "within", block = "block")
    )
  )
  expect_identical(
    attr(reordered, "overlaps")$resolved,
    attr(compound, "overlaps")$resolved
  )
  expect_error(
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = c(block, person),
      overlaps = exante_overlaps(
        frames = list(a = register_a, b = register_b),
        by = c(block = "block")
      )
    ),
    regexp = "names of `by` must be the key columns of the stack",
    class = "samplyr_error_stack_frames_overlaps"
  )
  expect_error(
    exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(block = "block", person = NA)
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
})

test_that("the mapping printed for a key with a non-syntactic name is valid R", {
  p <- data.frame(id = 1:10, ina = TRUE, inb = TRUE)
  p[["block id"]] <- 1
  a <- execute(draw(sampling_design(), n = 4), p, seed = 1)
  b <- execute(draw(sampling_design(), n = 5), p, seed = 2)
  cnd <- expect_error(
    stack_frames(
      a = a,
      b = b,
      membership = c(a = "ina", b = "inb"),
      key = c(`block id`, id),
      overlaps = exante_overlaps(list(a = p, b = p), by = c(id = "id"))
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  printed <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(cnd)))
  mapping <- regmatches(printed, regexpr("by = c\\(.*?\"\\)", printed))
  expect_identical(
    eval(str2lang(sub("^by = ", "", mapping))),
    c(`block id` = "block id", id = "id")
  )
})

test_that("print reports values computed from the registers, not declared", {
  output <- capture.output(print(exante_stack()))
  expect_true(any(grepl("computed from the registers", output)))
})

test_that("a pool without computable values is rejected with its stage", {
  frame <- data.frame(id = 1:4, size = 100)
  design <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50)
  for (attempt in list(
    function() exante_expectation(design, frame, key = id),
    function() frame_summary(design, frame)
  )) {
    err <- tryCatch(attempt(), error = identity)
    expect_s3_class(err, "samplyr_error_exante_unsupported")
    expect_match(conditionMessage(err), "Stage 1", fixed = TRUE)
    expect_match(
      conditionMessage(err),
      "exceeds the requested sample size",
      fixed = TRUE
    )
  }
})

## A frame rejected by execute() has no ex-ante probabilities

test_that("exante_expectation() rejects the frame values that execute() rejects", {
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
      exante_expectation(d, frame, key = id),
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

test_that("a pool with total size zero is rejected on every route", {
  frame <- data.frame(
    id = 1:6,
    psu = rep(1:2, each = 3),
    size = c(1, 1, 1, 0, 0, 0)
  )
  two_stage <- function(first, second, n_second) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 1, method = first) |>
      add_stage() |>
      draw(n = n_second, method = second, mos = size)
  }
  cases <- list(
    one_stage = list(
      design = sampling_design() |>
        stratify_by(psu) |>
        draw(n = 1, method = "pps_poisson", mos = size),
      class = "samplyr_error_mos_zero_sum",
      stage = 1L
    ),
    wor_parent = list(
      design = two_stage("srswor", "pps_poisson", 1),
      class = "samplyr_error_mos_zero_sum",
      stage = 2L
    ),
    wr_parent = list(
      design = two_stage("srswr", "pps_poisson", 1),
      class = "samplyr_error_mos_zero_sum",
      stage = 2L
    ),
    short_pool = list(
      design = two_stage("srswr", "pps_brewer", 2),
      frame = transform(frame, size = c(1, 1, 1, 1, 0, 0)),
      class = "samplyr_error_mos_too_few_positive",
      stage = 2L
    )
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    d <- case$design
    fr <- case$frame %||% frame
    quiet <- function(expr) {
      withCallingHandlers(
        expr,
        samplyr_warning_mos_zero = function(w) invokeRestart("muffleWarning")
      )
    }
    expect_error(quiet(execute(d, fr, seed = 1)), class = case$class, info = nm)
    expect_error(quiet(validate_frame(d, fr)), class = case$class, info = nm)
    err <- expect_error(
      quiet(exante_expectation(d, fr, key = id)),
      class = case$class,
      info = nm
    )
    expect_identical(err$stage, case$stage, info = nm)
    for (level in c("allocation", "expectations")) {
      verdict <- quiet(
        compare_designs(d, d, fr, key = id, level = level)
      )$verdict
      expect_identical(verdict, "unresolved", info = paste(nm, level))
    }
  }
  expect_error(
    quiet(exante_digest(cases$wor_parent$design, frame)),
    class = "samplyr_error_mos_zero_sum"
  )

  # Oracle: closed form, a pool with a positive size has 1 * size / 2.
  partial <- transform(frame, size = c(1, 1, 1, 0, 1, 1))
  resolved <- quiet(exante_expectation(
    cases$one_stage$design,
    partial,
    key = id
  ))
  expect_identical(
    resolved$expectation,
    c(1, 1, 1, 0, 1, 1) / c(3, 3, 3, 2, 2, 2)
  )
})

test_that("a design rejected by execute() for its stages is rejected on every route", {
  frame <- data.frame(id = 1:8, a = rep(1:2, each = 4), b = rep(1:4, each = 2))
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(a) |>
    draw(n = 1, method = "cube") |>
    add_stage() |>
    cluster_by(b) |>
    draw(n = 1, method = "cube")
  three <- two |> add_stage() |> draw(n = 1, method = "cube")
  refused <- function(expr) {
    expect_error(expr, class = "samplyr_error_draw_method_argument")
  }
  refused(execute(three, frame, seed = 1))
  refused(validate_frame(three, frame))
  refused(exante_expectation(three, frame, key = id))
  refused(exante_digest(three, frame))
  refused(compare_designs(three, two, frame, key = id))
  refused(compare_designs(three, two, frame, key = id, level = "expectations"))
  # Oracle: closed form, one cluster of two at each of the two stages.
  expect_identical(
    exante_expectation(two, frame, key = id)$expectation,
    rep(1 / 4, 8)
  )
})

test_that("no route computes a stage below a reserve before the sample is finalized", {
  frame <- data.frame(id = 1:16, psu = rep(1:4, each = 4))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, reserve = 1) |>
    add_stage() |>
    draw(n = 2)
  refused <- function(expr) {
    expect_error(expr, class = "samplyr_error_reserve_unsettled")
  }
  refused(execute(design, frame, seed = 1))
  refused(validate_frame(design, frame))
  refused(exante_expectation(design, frame, key = id))
  refused(exante_digest(design, frame))
  for (level in c("allocation", "expectations")) {
    result <- compare_designs(design, design, frame, key = id, level = level)
    expect_identical(result$verdict, "unresolved", info = level)
  }
  # The listing stage alone, and a listed sample continued before the sample
  # is finalized.
  expect_true(validate_frame(design, frame, stages = 1))
  listed <- execute(design, frame, stages = 1, seed = 1)
  refused(validate_frame(listed, frame))
  refused(execute(listed, frame, seed = 2))
})

test_that("missing values of a later stage are rejected over the whole register", {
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
  # Every unit requires a value, including those in PSUs that a draw may not
  # select.
  expect_error(
    exante_expectation(design, frame, key = id),
    class = "samplyr_error_frame_invalid"
  )
})

test_that("exante_probabilities() is no longer exported", {
  exports <- getNamespaceExports("samplyr")
  expect_false("exante_probabilities" %in% exports)
  expect_true("exante_expectation" %in% exports)
})

## A stack with a frame in which a unit can be selected more than once

# Frame a contains units 1 to 6, with 3 selected without replacement. Frame b
# contains units 3 to 8, of total size 32, with 8 multinomial draws. Frame c
# contains units 5 to 8, with 6 draws with replacement.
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

# The closed-form value of each unit in each frame, 0 outside the frame.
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

test_that("the stack fixture has units above one expected hit", {
  population <- hits_stack_population()
  expect_identical(sum(population$size[population$in_b]), 32)
  expected <- hits_stack_expected()
  expect_identical(max(expected[, "b"]), 2)
  expect_identical(max(rowSums(expected)), 4)
})

# Oracle: closed form (rung 1). The record contains, for each selected row, the
# value of its unit in every frame, written here from the population alone.
test_that("a stack gives expected hits for a frame with repeated hits", {
  stack <- hits_stack()
  record <- attr(stack, "overlaps")
  expected <- hits_stack_expected()[, c("a", "b")]
  for (nm in c("a", "b")) {
    expect_identical(
      unname(record$resolved[[nm]]),
      unname(expected[stack[[nm]]$pid, ]),
      info = nm
    )
  }
  # The sample contains the case: a unit hit twice, with a value above one.
  expect_gt(anyDuplicated(stack$b$pid), 0L)
  expect_gt(max(record$resolved$b[, "b"]), 1)
  expect_identical(
    record$expectation_kind,
    c(a = "inclusion_probability", b = "expected_hits")
  )
  expect_identical(record$expectation_quality, c(a = "exact", b = "exact"))
  expect_identical(record$scale, "probabilities")

  output <- paste(capture.output(print(stack)), collapse = "\n")
  expect_match(
    output,
    "\nhits     expected numbers of hits for b",
    fixed = TRUE
  )
  plain <- paste(capture.output(print(exante_stack())), collapse = "\n")
  expect_no_match(plain, "expected numbers of hits", fixed = TRUE)
})

# Oracle: closed form (rung 1). Under the expected estimator a selected row
# of unit k weighs 1 / (e_ak + e_bk + ...), with e written from the
# population and never read from the package.
test_that("the expected estimator weighs rows by the summed expectations", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  expected <- hits_stack_expected()
  population <- hits_stack_population()
  checked <- character()
  for (frames in list(c("a", "b"), c("a", "b", "c"))) {
    stack <- hits_stack(frames)
    replicates <- as_svrepdesign(
      stack,
      estimator = "expected",
      replicates = 20
    )
    total <- rowSums(expected[, frames, drop = FALSE])
    expect_gt(max(total[replicates$variables$pid]), 1)
    expect_equal(
      as.numeric(weights(replicates, "sampling")),
      1 / total[replicates$variables$pid],
      tolerance = 1e-12
    )
    expect_identical(
      attr(replicates, "samplyr_overlap_expectation_quality"),
      stats::setNames(rep("exact", length(frames)), frames)
    )
    # The same rows by hand: sum of y / (summed expectations).
    estimate <- survey::svytotal(~y, replicates)
    rows <- unlist(lapply(frames, function(nm) stack[[nm]]$pid))
    expect_equal(
      as.numeric(coef(estimate)),
      sum(population$y[rows] / total[rows]),
      tolerance = 1e-12
    )
    checked <- c(checked, paste(frames, collapse = "+"))
  }
  expect_setequal(checked, c("a+b", "a+b+c"))
})

# Oracle: enumeration from the definition (rung 2). Three units. Frame a
# contains units 1 and 2, with one selected. Frame b contains all three, with
# two draws with replacement. The 2 * 9 outcomes are equally likely, and the
# estimator sums y / (e_a + e_b) over the three selected rows. Only the
# expectations come from the package.
test_that("the expected estimator is unbiased over every outcome", {
  population <- data.frame(pid = 1:3, y = c(3, 5, 11))
  e_a <- exante_expectation(
    sampling_design() |> draw(n = 1),
    population[1:2, ],
    key = pid
  )
  e_b <- exante_expectation(
    sampling_design() |> draw(n = 2, method = "srswr"),
    population,
    key = pid
  )
  expect_identical(e_b$expectation_kind, rep("expected_hits", 3))
  e <- e_b$expectation
  e[1:2] <- e[1:2] + e_a$expectation
  outcomes <- expand.grid(a = 1:2, b1 = 1:3, b2 = 1:3)
  expect_identical(nrow(outcomes), 18L)
  y_over_e <- population$y / e
  estimates <- y_over_e[outcomes$a] +
    y_over_e[outcomes$b1] +
    y_over_e[outcomes$b2]
  expect_gt(length(unique(round(estimates, 8))), 1)
  expect_equal(mean(estimates), sum(population$y), tolerance = 1e-12)
})

test_that("a frame with repeated hits must be computed from the register of that frame", {
  population <- hits_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  other_b <- register_b
  other_b$size <- rev(other_b$size)
  err <- expect_error(
    stack_frames(
      a = sampling_design() |> draw(n = 3) |> execute(register_a, seed = 1),
      b = sampling_design() |>
        draw(n = 8, method = "pps_multinomial", mos = size) |>
        execute(register_b, seed = 4),
      membership = c(a = "in_a", b = "in_b"),
      key = pid,
      overlaps = exante_overlaps(
        frames = list(a = register_a, b = other_b),
        by = c(pid = "pid")
      )
    ),
    class = "samplyr_error_stack_frames_overlaps"
  )
  # A component that is not an occasion gets the cause of the register.
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "must be the frame used by `execute()` for its component",
    fixed = TRUE
  )
})

# Oracle: closed form (rung 1). Frame b draws 4 blocks of 3 with replacement
# and one of the two units of each hit: (4 / 3) * (1 / 2).
test_that("a multistage frame with repeated hits is computed in a stack", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  population <- hits_stack_population()
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  stack <- stack_frames(
    a = sampling_design() |> draw(n = 3) |> execute(register_a, seed = 1),
    b = sampling_design() |>
      add_stage() |>
      cluster_by(block) |>
      draw(n = 4, method = "srswr") |>
      add_stage() |>
      draw(n = 1) |>
      execute(register_b, seed = 3),
    membership = c(a = "in_a", b = "in_b"),
    key = pid,
    overlaps = exante_overlaps(
      frames = list(a = register_a, b = register_b),
      by = c(pid = "pid")
    )
  )
  record <- attr(stack, "overlaps")
  expect_identical(
    record$expectation_kind,
    c(a = "inclusion_probability", b = "expected_hits")
  )
  e_b <- (4 / 3) * (1 / 2)
  for (nm in c("a", "b")) {
    pid <- stack[[nm]]$pid
    expect_equal(
      unname(record$resolved[[nm]]),
      unname(cbind(
        ifelse(population$in_a[pid], 3 / 6, 0),
        ifelse(population$in_b[pid], e_b, 0)
      )),
      tolerance = 1e-12,
      info = nm
    )
  }
  expect_gt(max(table(stack$b$block)), 1L)
})

test_that("as_svydesign() still rejects a frame drawn with replacement", {
  skip_if_not_installed("survey")
  expect_error(
    as_svydesign(hits_stack(), estimator = "expected"),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
})

## Panels and occasions

# Panels are assigned by execute() and are not part of a design. Oracle:
# closed form, 40 of 240 units, and half the panels active at an occasion.
test_that("the value is that of the master, and the weights of an occasion include its activation", {
  frame <- data.frame(id = 1:240)
  schedule <- data.frame(
    panel = rep(1:4, times = 2),
    period = rep(1:2, each = 4),
    active = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
  )
  design <- sampling_design() |> draw(n = 40)
  resolved <- exante_expectation(design, frame, key = id)
  expect_identical(resolved$expectation, rep(40 / 240, 240))

  master <- execute(design, frame, seed = 1, panels = schedule)
  expect_identical(1 / master$.weight, rep(40 / 240, 40))
  occasion <- execute(master, period = 2)
  expect_identical(nrow(occasion), 20L)
  expect_equal(1 / occasion$.weight, rep(20 / 240, 20), tolerance = 1e-12)
  expect_identical(
    exante_expectation(get_design(occasion), frame, key = id),
    resolved
  )
  for (not_a_design in list(master, occasion)) {
    expect_error(
      exante_expectation(not_a_design, frame, key = id),
      class = "samplyr_error_exante_unsupported"
    )
  }
})

test_that("an occasion in a stack with computed overlaps is rejected with its cause", {
  population <- data.frame(
    id = 1:240,
    in_a = rep(c(TRUE, FALSE), times = c(160, 80)),
    in_b = rep(c(FALSE, TRUE), times = c(80, 160))
  )
  # The declared probabilities of the occasion: 40 of 160 with half the
  # panels active, and 30 of 160.
  population$p_a <- ifelse(population$in_a, 20 / 160, 0)
  population$p_b <- ifelse(population$in_b, 30 / 160, 0)
  register_a <- population[population$in_a, , drop = FALSE]
  register_b <- population[population$in_b, , drop = FALSE]
  schedule <- data.frame(
    panel = rep(1:4, times = 2),
    period = rep(1:2, each = 4),
    active = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
  )
  master <- sampling_design() |>
    draw(n = 40) |>
    execute(register_a, seed = 1, panels = schedule)
  other <- sampling_design() |> draw(n = 30) |> execute(register_b, seed = 2)
  stack <- function(a, overlaps) {
    stack_frames(
      a = a,
      b = other,
      membership = c(a = "in_a", b = "in_b"),
      key = id,
      overlaps = overlaps
    )
  }
  resolve <- exante_overlaps(
    frames = list(a = register_a, b = register_b),
    by = c(id = "id")
  )

  # The master is accepted, because panels change no probability.
  expect_s3_class(stack(master, resolve), "frame_stack")

  err <- expect_error(
    stack(execute(master, period = 2), resolve),
    class = "samplyr_error_stack_frames_overlaps"
  )
  message <- cli::ansi_strip(conditionMessage(err))
  expect_match(message, "activation of its panels", fixed = TRUE)
  expect_match(message, "Stack the master", fixed = TRUE)
  expect_no_match(message, "for its component", fixed = TRUE)

  # Declared probabilities build the stack, and both exports reject the
  # occasion, which is a two-phase sample.
  declared <- stack(
    execute(master, period = 2),
    declared_overlaps(a = "p_a", b = "p_b", scale = "probabilities")
  )
  expect_s3_class(declared, "frame_stack")
  skip_if_not_installed("survey")
  expect_error(
    as_svydesign(declared, estimator = "expected"),
    class = "samplyr_error_survey_multiframe_unsupported"
  )
  expect_error(
    as_svrepdesign(declared, estimator = "expected"),
    class = "samplyr_error_svrep_twophase_unsupported"
  )
})

test_that("a weight or an expectation outside the range of a double is rejected", {
  # Stage probabilities near 1e-160 are valid, and their product underflows a
  # double.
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
  # Oracle: closed form. Without the tiny sizes, 1/2 at each stage.
  usual <- transform(frame, size1 = 1, size2 = 1, u = 0.9, v = 0.8)
  expect_equal(
    exante_expectation(design, usual, key = id)$expectation,
    rep(1 / 9, 9)
  )
  # A probability of zero stays zero and is accepted.
  none <- transform(usual, size2 = rep(c(0, 1, 1), 3))
  expect_equal(
    suppressWarnings(
      exante_expectation(design, none, key = id),
      classes = "samplyr_warning_mos_zero"
    )$expectation,
    rep(c(0, 1 / 6, 1 / 6), 3)
  )
})
