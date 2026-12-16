test_that("PRN with bernoulli gives deterministic selection", {
  frame <- data.frame(
    id = 1:50,
    u = runif(50)
  )

  r1 <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli", prn = u) |>
    execute(frame, seed = 1)

  r2 <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli", prn = u) |>
    execute(frame, seed = 999)

  expect_equal(sort(r1$id), sort(r2$id))
})

test_that("PRN with pps_poisson gives deterministic selection", {
  frame <- data.frame(
    id = 1:50,
    size = sample(10:100, 50),
    u = runif(50)
  )

  r1 <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = size, prn = u) |>
    execute(frame, seed = 1)

  r2 <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = size, prn = u) |>
    execute(frame, seed = 999)

  expect_equal(sort(r1$id), sort(r2$id))
})

test_that("PRN with pps_sps gives deterministic fixed-size selection", {
  frame <- data.frame(
    id = 1:50,
    size = sample(10:100, 50),
    u = runif(50)
  )

  r1 <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size, prn = u) |>
    execute(frame, seed = 1)

  r2 <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size, prn = u) |>
    execute(frame, seed = 999)

  expect_equal(nrow(r1), 10)
  expect_equal(nrow(r2), 10)
  expect_equal(sort(r1$id), sort(r2$id))
})

test_that("PRN with pps_pareto gives deterministic fixed-size selection", {
  frame <- data.frame(
    id = 1:50,
    size = sample(10:100, 50),
    u = runif(50)
  )

  r1 <- sampling_design() |>
    draw(n = 10, method = "pps_pareto", mos = size, prn = u) |>
    execute(frame, seed = 1)

  r2 <- sampling_design() |>
    draw(n = 10, method = "pps_pareto", mos = size, prn = u) |>
    execute(frame, seed = 999)

  expect_equal(nrow(r1), 10)
  expect_equal(nrow(r2), 10)
  expect_equal(sort(r1$id), sort(r2$id))
})

test_that("PRN rejects incompatible methods", {
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "systematic", prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_cps", mos = size, prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_multinomial", mos = size, prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_chromy", mos = size, prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_systematic_mr", mos = size, prn = u),
    "prn.*only supported",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("PRN validates column existence at execution", {
  frame <- data.frame(id = 1:20, size = runif(20, 10, 100))

  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = missing_col) |>
      execute(frame, seed = 1),
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("PRN validates no NAs at execution", {
  frame <- data.frame(
    id = 1:10,
    size = 10:19,
    u = c(runif(9), NA)
  )

  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
      execute(frame, seed = 1),
    "NA",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("PRN validates range (0, 1) at execution", {
  frame_low <- data.frame(
    id = 1:10,
    size = 10:19,
    u = c(0, runif(9))
  )
  frame_high <- data.frame(
    id = 1:10,
    size = 10:19,
    u = c(runif(9), 1)
  )

  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
      execute(frame_low, seed = 1),
    "\\(0, 1\\)",
    class = "samplyr_error_frame_invalid"
  )
  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
      execute(frame_high, seed = 1),
    "\\(0, 1\\)",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("PRN validates numeric type at execution", {
  frame <- data.frame(
    id = 1:10,
    size = 10:19,
    u = letters[1:10]
  )

  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
      execute(frame, seed = 1),
    "numeric",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("pps_sps works without PRN", {
  frame <- data.frame(
    id = 1:20,
    size = sample(10:100, 20)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_sps", mos = size) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.weight > 0))
  expect_true(all(is.finite(result$.weight)))
})

test_that("pps_pareto works without PRN", {
  frame <- data.frame(
    id = 1:20,
    size = sample(10:100, 20)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_pareto", mos = size) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.weight > 0))
  expect_true(all(is.finite(result$.weight)))
})

test_that("PRN with pps_sps works under stratification", {
  frame <- data.frame(
    id = 1:40,
    stratum = rep(c("A", "B"), each = 20),
    size = sample(10:100, 40),
    u = runif(40)
  )

  r1 <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
    execute(frame, seed = 1)

  r2 <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
    execute(frame, seed = 999)

  expect_equal(nrow(r1), 10)
  expect_equal(sort(r1$id), sort(r2$id))
})

test_that("prn is stored in draw_spec", {
  d <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size, prn = u)

  expect_equal(d$stages[[1]]$draw_spec$prn, "u")
})

test_that("prn defaults to NULL in draw_spec", {
  d <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size)

  expect_null(d$stages[[1]]$draw_spec$prn)
})

test_that("validate_frame detects PRN issues", {
  design <- sampling_design() |>
    draw(n = 5, method = "pps_sps", mos = size, prn = u)

  # Missing PRN variable
  frame_no_prn <- data.frame(id = 1:10, size = 10:19)
  expect_error(
    validate_frame(design, frame_no_prn),
    "PRN",
    class = "samplyr_error_frame_missing_vars"
  )

  # Non-numeric PRN
  frame_char_prn <- data.frame(id = 1:10, size = 10:19, u = letters[1:10])
  expect_error(
    validate_frame(design, frame_char_prn),
    "numeric",
    class = "samplyr_error_frame_invalid"
  )

  # PRN with NAs
  frame_na_prn <- data.frame(id = 1:10, size = 10:19, u = c(runif(9), NA))
  expect_error(
    validate_frame(design, frame_na_prn),
    "contains NA values (every unit requires a value, new units included)",
    fixed = TRUE,
    class = "samplyr_error_frame_invalid"
  )

  # PRN out of range
  frame_bad_prn <- data.frame(
    id = 1:10,
    size = 10:19,
    u = seq(0, 0.9, length.out = 10)
  )
  expect_error(
    validate_frame(design, frame_bad_prn),
    "\\(0, 1\\)",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("prn is displayed in print output", {
  d <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = size, prn = u)

  output <- capture.output(print(d))
  expect_true(any(grepl("prn = u", output)))
})

## Permanent random numbers shared between the stages of a design

# Two stages of Bernoulli at rate 1/2, reading `first` and then `second`.
two_stage_bernoulli <- function(first, second) {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(
      frac = 0.5,
      method = "bernoulli",
      prn = {{ first }},
      on_empty = "silent"
    ) |>
    add_stage() |>
    draw(
      frac = 0.5,
      method = "bernoulli",
      prn = {{ second }},
      on_empty = "silent"
    )
}

test_that("a stage reusing the PRNs of a stage above is an error on every route", {
  frame <- data.frame(id = 1:2, psu = 1:2, u = c(0.25, 0.75), v = c(0.6, 0.3))
  shared <- two_stage_bernoulli(u, u)
  refused <- function(expr) {
    expect_error(expr, class = "samplyr_error_prn_shared")
  }
  refused(execute(shared, frame, seed = 1))
  refused(validate_frame(shared, frame))
  refused(exante_expectation(shared, frame, key = id))

  first <- execute(shared, frame, stages = 1, seed = 1)
  refused(execute(first, frame, seed = 2))
  # A listing with the stage 1 PRN of its unit.
  listing <- data.frame(psu = first$psu, id = first$id, u = first$u)
  refused(execute(first, listing, seed = 2))

  # A copy in a separate register.
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75))
  units <- data.frame(
    psu = rep(1:2, each = 2),
    id = 1:4,
    u = rep(psus$u, each = 2)
  )
  refused(execute(shared, psus, units, seed = 1))

  # A stage two levels down.
  three <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent") |>
    add_stage() |>
    cluster_by(id) |>
    draw(frac = 0.5, method = "bernoulli", prn = v, on_empty = "silent") |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  err <- expect_error(
    exante_expectation(three, transform(frame, person = id), key = id),
    class = "samplyr_error_prn_shared"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "The permanent random numbers of stage 3 repeat those used at stage 1",
    fixed = TRUE
  )
})

test_that("stages with separate PRNs multiply their probabilities", {
  # Oracle: enumeration of the four equally likely PRN pairs of one unit,
  # one value below the rate and one above at each stage.
  design <- two_stage_bernoulli(u, v)
  grid <- expand.grid(u = c(0.2, 0.7), v = c(0.3, 0.8))
  selected <- vapply(
    seq_len(nrow(grid)),
    function(i) {
      frame <- data.frame(id = 1L, psu = 1L, u = grid$u[[i]], v = grid$v[[i]])
      nrow(execute(design, frame, seed = 1))
    },
    integer(1)
  )
  expect_identical(selected, c(1L, 0L, 0L, 0L))
  frame <- data.frame(id = 1:2, psu = 1:2, u = 0.2, v = 0.3)
  expect_identical(
    exante_expectation(design, frame, key = id)$expectation,
    rep(mean(selected), 2)
  )
  expect_identical(execute(design, frame, seed = 1)$.weight, c(4, 4))

  # A register of units with its own column named as the one above.
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75))
  units <- data.frame(
    psu = rep(1:2, each = 2),
    id = 1:4,
    u = c(0.1, 0.7, 0.2, 0.9)
  )
  sample <- execute(two_stage_bernoulli(u, u), psus, units, seed = 1)
  expect_identical(sample$id, 1L)
  expect_identical(sample$.weight, 4)
})

test_that("a stage that takes every unit may share the PRNs of another", {
  # Oracle: closed form, a census times a Bernoulli rate of 1/2.
  frame <- data.frame(id = 1:4, psu = 1:4, u = c(0.25, 0.75, 0.2, 0.8))
  census_above <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1, method = "bernoulli", prn = u) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  expect_identical(
    exante_expectation(census_above, frame, key = id)$expectation,
    rep(0.5, 4)
  )
  sample <- execute(census_above, frame, seed = 1)
  expect_identical(sort(sample$id), c(1L, 3L))
  expect_identical(sample$.weight, c(2, 2))

  census_below <- two_stage_bernoulli(u, u)
  census_below$stages[[2]]$draw_spec$frac <- 1
  expect_identical(
    exante_expectation(census_below, frame, key = id)$expectation,
    rep(0.5, 4)
  )
})

test_that("a shared PRN leaves a comparison unresolved, with its reason", {
  frame <- data.frame(id = 1:2, psu = 1:2, u = c(0.25, 0.75), v = c(0.6, 0.3))
  shared <- two_stage_bernoulli(u, u)
  independent <- two_stage_bernoulli(u, v)
  for (level in c("allocation", "expectations")) {
    result <- compare_designs(
      shared,
      independent,
      frame,
      key = id,
      level = level
    )
    expect_identical(result$verdict, "unresolved")
    expect_true(any(grepl(
      "x: The permanent random numbers of stage 2 repeat those used at stage 1",
      result$checks$detail,
      fixed = TRUE
    )))
  }
})

test_that("the guard reads the values a stage above drew on, not a column", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  three <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    bern(u) |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(frac = 1) |>
    add_stage() |>
    bern(u)
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75))
  ssus <- data.frame(psu = 1:2, ssu = 1:2)
  # Stage 2's register drops u and stage 3's copies stage 1's, so a unit passes
  # both thresholds with probability 1/2, and the product would weight it 4.
  units <- data.frame(psu = 1:2, ssu = 1:2, id = 1:2, u = psus$u)
  expect_error(
    execute(three, psus, ssus, units, seed = 1),
    class = "samplyr_error_prn_shared"
  )
  first <- execute(three, psus, stages = 1, seed = 1)
  second <- execute(first, ssus, stages = 2, seed = 2)
  expect_error(
    execute(second, units, seed = 3),
    class = "samplyr_error_prn_shared"
  )
  expect_error(
    validate_frame(second, units),
    class = "samplyr_error_prn_shared"
  )

  # Stage 2's unused u is copied at stage 3, independent of stage 1. Oracle:
  # closed form, unit 1 has 1/2 at stage 1 and 1/2 at stage 3.
  ssus_u <- data.frame(psu = 1:2, ssu = 1:2, u = c(0.35, 0.85))
  units_u <- data.frame(psu = 1:2, ssu = 1:2, id = 1:2, u = ssus_u$u)
  sample <- execute(three, psus, ssus_u, units_u, seed = 1)
  expect_identical(sample$id, 1L)
  expect_identical(sample$.weight, 4)
})

test_that("a stage copying some PRNs from above, under any name, is refused", {
  two <- two_stage_bernoulli(u, w)
  psus <- data.frame(psu = 1:4, u = c(0.1, 0.3, 0.6, 0.8))
  units <- data.frame(
    psu = rep(1:4, each = 2),
    id = 1:8,
    w = c(0.1, 0.55, 0.42, 0.05, 0.61, 0.2, 0.93, 0.45)
  )
  err <- expect_error(
    execute(two, psus, units, seed = 1),
    class = "samplyr_error_prn_shared"
  )
  expect_match(
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
    "On 1 row, w has the value of u on which the unit of the row was selected",
    fixed = TRUE
  )
  units$w[1] <- 0.11
  expect_no_error(execute(two, psus, units, seed = 1))
})

test_that("a census by size or by certainty draws nothing on its PRNs", {
  # Oracle: closed form, a census at one stage and 1/2 at the other.
  frame <- data.frame(id = 1:4, psu = 1:4, u = c(0.25, 0.75, 0.2, 0.8))
  census_above <- two_stage_bernoulli(u, u)
  census_above$stages[[1]]$draw_spec$frac <- NULL
  census_above$stages[[1]]$draw_spec$n <- 4
  expect_identical(
    exante_expectation(census_above, frame, key = id)$expectation,
    rep(0.5, 4)
  )
  census_below <- two_stage_bernoulli(u, u)
  census_below$stages[[2]]$draw_spec$frac <- NULL
  census_below$stages[[2]]$draw_spec$n <- 1
  expect_identical(
    exante_expectation(census_below, frame, key = id)$expectation,
    rep(0.5, 4)
  )
  # A census given as the size of each stratum.
  frame$h <- c("a", "a", "b", "b")
  by_stratum <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = c(a = 2, b = 2), method = "bernoulli", prn = u) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  expect_identical(
    exante_expectation(by_stratum, frame, key = id)$expectation,
    rep(0.5, 4)
  )

  # A unit drawn with certainty is selected for every PRN, so a later stage
  # may copy it, and only it.
  sized <- data.frame(
    id = 1:4,
    psu = 1:4,
    size = c(1, 1, 1, 50),
    u = c(0.01, 0.6, 0.7, 0.8)
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_poisson", mos = size, prn = u) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  first <- suppressWarnings(
    execute(design, sized, stages = 1, seed = 1),
    classes = "samplyr_warning_poisson_shortfall"
  )
  expect_identical(sort(first$id), c(1L, 4L))
  expect_identical(first$.weight[first$id == 4L], 1)
  certain <- data.frame(psu = 4L, id = 4L, u = 0.8)
  expect_no_error(execute(first, certain, seed = 2))
  # Every route that draws nothing reads the same certainty unit, whose w
  # alone copies its u.
  sized$w <- c(0.11, 0.21, 0.31, 0.8)
  design$stages[[2]]$draw_spec$prn <- "w"
  expect_true(validate_frame(design, sized))
  expect_equal(
    exante_expectation(design, sized, key = id)$expectation,
    c(rep(2 / 53 * 0.5, 3), 0.5)
  )
  expect_no_error(suppressWarnings(
    execute(design, sized, seed = 1),
    classes = "samplyr_warning_poisson_shortfall"
  ))
  drawn <- data.frame(psu = c(1L, 4L), id = c(1L, 4L), u = c(0.01, 0.8))
  expect_error(
    execute(first, drawn, seed = 2),
    class = "samplyr_error_prn_shared"
  )
})

test_that("each hit of a unit is compared with its own PRNs", {
  psus <- data.frame(psu = 1L)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "srswr") |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent") |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  first <- execute(design, psus, stages = 1, seed = 1)
  expect_identical(first$.draw_1, 1:2)
  # In the listing, each hit of the unit has a separate row and PRN.
  ssus <- data.frame(psu = 1L, ssu = 1L, u = c(0.1, 0.2), .draw_1 = 1:2)
  middle <- execute(first, ssus, stages = 2, seed = 2)
  # Each hit's unit has the other hit's value, not its own.
  units <- transform(ssus, id = 1:2, u = c(0.2, 0.1))
  expect_no_error(execute(middle, units, seed = 3))
  # A row without a hit number is drawn under both hits, and so copies one.
  common <- data.frame(psu = 1L, ssu = 1L, id = 1L, u = 0.2)
  expect_error(execute(middle, common), class = "samplyr_error_prn_shared")
  expect_error(
    validate_frame(middle, common),
    class = "samplyr_error_prn_shared"
  )
})

test_that("a replicated stage keeps the PRN record of the stages above", {
  four <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent") |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(frac = 1) |>
    add_stage() |>
    cluster_by(tsu) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75))
  ssus <- data.frame(psu = 1:2, ssu = 1:2)
  tsus <- transform(ssus, tsu = 1:2)
  units <- transform(tsus, id = 1:2, u = psus$u)
  first <- execute(four, psus, stages = 1, seed = 1)
  stack <- execute(first, ssus, stages = 2, seed = 2, reps = 2)
  one <- dplyr::filter(stack, .replicate == 1L)
  expect_error(
    validate_frame(one, units, stages = 3:4),
    class = "samplyr_error_prn_shared"
  )
  # A stack continued replicate by replicate keeps it too.
  deeper <- execute(stack, tsus, stages = 3, seed = 3)
  one <- dplyr::filter(deeper, .replicate == 2L)
  expect_error(
    execute(one, units, seed = 4),
    class = "samplyr_error_prn_shared"
  )
})

test_that("a sample without its PRN record cannot continue on PRNs", {
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75))
  units <- transform(psus, id = psu)
  first <- execute(two_stage_bernoulli(u, u), psus, stages = 1, seed = 1)
  # A sample without the record has none.
  attr(first, "metadata")$prn_record <- NULL
  expect_error(
    validate_frame(first, units),
    class = "samplyr_error_prn_record_missing"
  )
  expect_error(
    execute(first, units, seed = 2),
    class = "samplyr_error_prn_record_missing"
  )
  # A later stage drawing no PRNs needs no record.
  plain <- two_stage_bernoulli(u, NULL)
  first <- execute(plain, psus, stages = 1, seed = 1)
  attr(first, "metadata")$prn_record <- NULL
  expect_no_error(execute(first, units, seed = 2))
})

test_that("a unit drawn with replacement is not certain at one expected hit", {
  on.exit(sondage::unregister_method("prn_hits"), add = TRUE)
  # Each hit takes the first unit whose cumulative share passes a PRN.
  sondage::register_method(
    "prn_hits",
    type = "wr",
    sample_fn = function(hits, n = NULL, prn = NULL, ...) {
      if (is.null(prn)) {
        prn <- stats::runif(length(hits))
      }
      rep.int(which(prn[1L] < cumsum(hits / sum(hits)))[1L], n)
    },
    probabilities = "exact",
    supports_prn = TRUE
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_prn_hits", mos = size, prn = u) |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent")
  psus <- data.frame(psu = 1:2, u = c(0.25, 0.75), size = 1)
  units <- transform(psus, id = psu)
  first <- execute(design, psus, stages = 1, seed = 1)
  # Two expected hits over two units of one size: a weight of one each.
  expect_identical(first$.weight, c(1, 1))
  expect_error(
    execute(first, units, seed = 2),
    class = "samplyr_error_prn_shared"
  )
  expect_error(
    execute(design, psus, units, seed = 1),
    class = "samplyr_error_prn_shared"
  )
})

test_that("the guard accepts any cluster id and leaves the check of a PRN's type to the draw", {
  psus <- data.frame(.prn = c("x", "y"), u = c(0.25, 0.75))
  units <- transform(psus, id = 1:2, w = c(0.11, 0.21))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(.prn) |>
    draw(frac = 0.5, method = "bernoulli", prn = u, on_empty = "silent") |>
    add_stage() |>
    draw(frac = 0.5, method = "bernoulli", prn = w, on_empty = "silent")
  expect_no_error(execute(design, psus, units, seed = 1))
  units$w[1] <- psus$u[1]
  expect_error(
    execute(design, psus, units, seed = 1),
    class = "samplyr_error_prn_shared"
  )
  units$w <- c("a", "b")
  expect_error(
    execute(design, psus, units, seed = 1),
    class = "samplyr_error_frame_invalid"
  )
})

test_that("a later phase is checked against the PRNs its rows were drawn on", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  # Phase 1 takes ids 1 to 4, on u at stage 1 and w at stage 2.
  frame <- data.frame(
    psu = rep(1:4, each = 2),
    id = 1:8,
    u = rep(c(0.1, 0.3, 0.6, 0.8), each = 2),
    w = c(0.05, 0.2, 0.35, 0.45, 0.55, 0.65, 0.75, 0.9)
  )
  first <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    bern(u) |>
    add_stage() |>
    bern(w) |>
    execute(frame, seed = 1)
  expect_identical(first$id, 1:4)
  for (copy in c("u", "w")) {
    later <- sampling_design() |> bern(.data[[copy]])
    expect_error(
      validate_frame(later, first),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      execute(later, first, seed = 2),
      class = "samplyr_error_prn_shared"
    )
  }
  # Oracle: closed form, 1/4 in phase 1 and 1/2 on separate PRNs.
  own <- dplyr::mutate(first, z = c(0.2, 0.7, 0.4, 0.9))
  second <- execute(sampling_design() |> bern(z), own, seed = 2)
  expect_identical(second$id, c(1L, 3L))
  expect_identical(second$.weight, c(8, 8))
  # A copy under another name is a copy too.
  copied <- dplyr::mutate(first, z = u)
  expect_error(
    execute(sampling_design() |> bern(z), copied, seed = 2),
    class = "samplyr_error_prn_shared"
  )
})

test_that("a later phase is checked against every phase behind its rows", {
  bern <- function(design, prn, frac = 0.5) {
    draw(
      design,
      frac = frac,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  frame <- data.frame(
    id = 1:8,
    u = c(0.25, 0.1, 0.75, 0.9, 0.3, 0.2, 0.6, 0.45),
    v = c(0.2, 0.4, 0.7, 0.8, 0.15, 0.9, 0.35, 0.05)
  )
  on_u <- sampling_design() |> bern(u)
  on_v <- sampling_design() |> bern(v)
  first <- execute(on_u, frame, seed = 1)
  expect_identical(first$id, c(1L, 2L, 5L, 6L, 8L))
  refused <- function(design, source) {
    expect_error(
      execute(design, source, seed = 9),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      validate_frame(design, source),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      exante_expectation(design, source, key = id),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      frame_summary(design, source),
      class = "samplyr_error_prn_shared"
    )
  }
  # The record contains the last stage's values, for every current value of
  # the column.
  renamed <- dplyr::mutate(first, copy = u, u = seq(0.11, 0.19, by = 0.02))
  refused(sampling_design() |> bern(copy), renamed)
  # Rows in another order keep their own values.
  refused(on_u, first[5:1, ])
  # A phase that selects every row is between the two that share u.
  census <- execute(sampling_design() |> draw(frac = 1), first, seed = 2)
  refused(on_u, census)
  # Phase 3 is checked against phase 1 and against phase 2.
  second <- execute(on_v, first, seed = 2)
  expect_identical(second$id, c(1L, 2L, 5L, 8L))
  refused(on_u, second)
  refused(on_v, second)
  refused(
    sampling_design() |> bern(copy),
    dplyr::mutate(second, copy = u, u = v / 2)
  )
  # Oracle: closed form, 1/2 at each of three phases on separate PRNs.
  own <- dplyr::mutate(second, z = c(0.1, 0.6, 0.7, 0.2))
  third <- execute(sampling_design() |> bern(z), own, seed = 3)
  expect_identical(third$id, c(1L, 8L))
  expect_identical(third$.weight, c(8, 8))
  expect_identical(
    exante_expectation(sampling_design() |> bern(z), own, key = id)$expectation,
    rep(0.5, 4)
  )
  # A phase 1 that took every row drew nothing on its PRNs.
  all_rows <- execute(sampling_design() |> bern(u, frac = 1), frame, seed = 1)
  expect_identical(execute(on_u, all_rows, seed = 2)$.weight, rep(2, 5))
  # A source without the record of its last stage cannot be checked.
  bare <- first
  attr(bare, "metadata")$prn_record <- NULL
  expect_error(
    execute(on_u, bare, seed = 2),
    class = "samplyr_error_prn_record_missing"
  )
  expect_no_error(execute(sampling_design() |> draw(n = 2), bare, seed = 2))
})

test_that("a PRN tie on a row no selection can reach is not a copy", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  # Unit 1 has size zero at stage 2, and its row has its PSU's PRN.
  frame <- data.frame(
    id = 1:4,
    psu = rep(1:2, each = 2),
    ssu = 1:4,
    size = c(0, 1, 1, 1),
    u = c(0.1, 0.1, 0.2, 0.2),
    v = c(0.1, 0.15, 0.25, 0.35)
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    bern(u) |>
    add_stage() |>
    cluster_by(ssu) |>
    draw(n = 1, method = "pps_poisson", mos = size, on_empty = "silent") |>
    add_stage() |>
    bern(v)
  # The zero sizes are the point, so their warning is expected.
  suppressWarnings(classes = "samplyr_warning_mos_zero", {
    # Oracle: closed form. Stage 2 gives 0 and 1 in PSU 1, 1/2 each in PSU 2.
    expected <- c(0, 0.25, 0.125, 0.125)
    expect_identical(
      exante_expectation(design, frame, key = id)$expectation,
      expected
    )
    expect_true(validate_frame(design, frame))
    expect_no_error(frame_summary(design, frame))
    sample <- execute(design, frame, seed = 5)
    expect_identical(sample$.weight, 1 / expected[sample$id])
    first <- execute(design, frame, stages = 1, seed = 5)
    expect_true(validate_frame(first, frame, stages = 2:3))
    expect_no_error(execute(first, frame, stages = 2:3, seed = 5))
    # The same tie on a row a selection can reach is an error.
    reachable <- transform(frame, v = c(0.12, 0.1, 0.25, 0.35))
    expect_error(
      exante_expectation(design, reachable, key = id),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      execute(design, reachable, seed = 5),
      class = "samplyr_error_prn_shared"
    )
    expect_error(
      execute(first, reachable, stages = 2:3, seed = 5),
      class = "samplyr_error_prn_shared"
    )

    # A row its own stage cannot take, and a row under a PSU stage 1 cannot.
    own <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      bern(u) |>
      add_stage() |>
      draw(
        n = 1,
        method = "pps_poisson",
        mos = size,
        prn = w,
        on_empty = "silent"
      )
    expect_identical(
      exante_expectation(
        own,
        transform(frame, w = c(0.1, 0.6, 0.7, 0.8)),
        key = id
      )$expectation,
      c(0, 0.5, 0.25, 0.25)
    )
    expect_error(
      exante_expectation(
        own,
        transform(frame, w = c(0.3, 0.6, 0.2, 0.8)),
        key = id
      ),
      class = "samplyr_error_prn_shared"
    )
    above <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(
        n = 1,
        method = "pps_poisson",
        mos = size,
        prn = u,
        on_empty = "silent"
      ) |>
      add_stage() |>
      bern(v)
    psus <- data.frame(
      id = 1:4,
      psu = c(1L, 1L, 2L, 3L),
      size = c(0, 0, 1, 1),
      u = c(0.1, 0.1, 0.2, 0.3),
      v = c(0.1, 0.1, 0.5, 0.6)
    )
    expect_identical(
      exante_expectation(above, psus, key = id)$expectation,
      c(0, 0, 0.25, 0.25)
    )
    expect_error(
      exante_expectation(
        above,
        transform(psus, v = c(0.4, 0.5, 0.2, 0.6)),
        key = id
      ),
      class = "samplyr_error_prn_shared"
    )
  })
})

test_that("a listing separate from a phase is matched through its clusters", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  frame <- data.frame(hh = 1:3, u = c(0.1, 0.7, 0.2))
  first <- execute(sampling_design() |> bern(u), frame, seed = 1)
  expect_identical(first$hh, c(1L, 3L))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(frac = 1) |>
    add_stage() |>
    bern(v)
  # Each household's rows have the value the other household was drawn on.
  swapped <- data.frame(hh = 1:3, id = 1:3, v = c(0.2, 0.31, 0.1))
  expect_true(validate_frame(design, list(first, swapped)))
  # Oracle: closed form, 1/2 in phase 1, then every household and 1/2.
  second <- execute(design, first, swapped, seed = 2)
  expect_identical(second$id, c(1L, 3L))
  expect_identical(second$.weight, c(4, 4))
  stage1 <- execute(design, first, stages = 1, seed = 2)
  expect_identical(execute(stage1, swapped, seed = 2)$.weight, c(4, 4))
  # A household's own value is a copy, on every route.
  copied <- transform(swapped, v = c(0.1, 0.31, 0.35))
  expect_error(
    validate_frame(design, list(first, copied)),
    class = "samplyr_error_prn_shared"
  )
  expect_error(
    execute(design, first, copied, seed = 2),
    class = "samplyr_error_prn_shared"
  )
  expect_error(
    execute(stage1, copied, seed = 2),
    class = "samplyr_error_prn_shared"
  )
  # A double id matches the phase's integer id, as the stage link reads it.
  as_double <- transform(swapped, hh = as.numeric(hh))
  expect_identical(execute(design, first, as_double, seed = 2)$.weight, c(4, 4))
  expect_error(
    execute(design, first, transform(copied, hh = as.numeric(hh)), seed = 2),
    class = "samplyr_error_prn_shared"
  )
  # A character id stops the stage link with an error before any PRN is
  # read.
  expect_error(
    execute(design, first, transform(swapped, hh = as.character(hh)), seed = 2),
    class = "samplyr_error_frame_key_type"
  )
  # A cluster of several phase rows represents the values of all of them.
  people <- data.frame(
    psu = rep(1:3, each = 2),
    id = 1:6,
    u = c(0.1, 0.2, 0.3, 0.4, 0.15, 0.25)
  )
  drawn <- execute(sampling_design() |> bern(u), people, seed = 1)
  by_psu <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    bern(v)
  listing <- data.frame(
    psu = rep(1:3, each = 2),
    el = 1:6,
    v = c(0.3, 0.4, 0.1, 0.2, 0.6, 0.7)
  )
  expect_identical(
    execute(by_psu, drawn, listing, seed = 2)$.weight,
    rep(4, 4)
  )
  expect_error(
    execute(
      by_psu,
      drawn,
      transform(listing, v = replace(v, 2, 0.1)),
      seed = 2
    ),
    class = "samplyr_error_prn_shared"
  )
})

## PRNs below a stage that can select a unit more than once

# Oracle rung 1. One PSU is hit four times by srswr, and each hit draws a
# Bernoulli subsample at rate 1/2 on the same PRNs, so all four hits draw
# the same subsample S. Each selected row weighs 1/4 * 2, so the total is
# 2 * sum(y[S]), with variance sum(y^2) = 30 for y = 1:4. Read as four
# independent hits it would be 30 / 4, and the old exports gave SE 0.
prn_repeated_design <- function(method = "bernoulli", parent = "srswr") {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu)
  design <- if (parent == "srswr") {
    draw(design, n = 4, method = "srswr")
  } else {
    draw(design, n = 4, method = parent, mos = sz)
  }
  design <- add_stage(design)
  switch(
    method,
    srswor = draw(design, n = 2, prn = u),
    bernoulli = draw(design, frac = 0.5, method = method, prn = u),
    pps_poisson = draw(design, frac = 0.5, method = method, mos = m, prn = u),
    draw(design, n = 2, method = method, mos = m, prn = u)
  )
}

prn_repeated_frame <- function() {
  data.frame(
    psu = rep(1:2, each = 4),
    sz = rep(c(3, 1), each = 4),
    id = 1:8,
    u = c(0.1, 0.2, 0.6, 0.7, 0.15, 0.35, 0.55, 0.85),
    m = 1,
    y = rep(1:4, 2)
  )
}

test_that("PRNs reused across the hits of a unit are an error on every variance route", {
  skip_if_not_installed("survey")
  frame <- prn_repeated_frame()[1:4, ]
  design <- prn_repeated_design()
  expect_message(
    s <- execute(design, frame, seed = 2),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_identical(sum(s$.weight * s$y), 6)
  types <- c(
    "auto",
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "gen_boot",
    "fay_gen_rep"
  )
  refused <- character(0)
  for (type in types) {
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_prn_repeated_parent"
    )
    refused <- c(refused, type)
  }
  expect_error(
    as_svydesign(s),
    class = "samplyr_error_prn_repeated_parent"
  )
  expect_error(
    joint_expectation(s),
    class = "samplyr_error_prn_repeated_parent"
  )
  expect_setequal(refused, types)
  # The preflight reports the same on the sample and on the design.
  for (report in list(
    variance_estimators(s),
    variance_estimators(design, frame)
  )) {
    exported <- !report$status %in% "not_applicable" &
      report$estimator != "Random groups"
    expect_true(all(report$status[exported] == "unsupported"))
    expect_true(all(
      report$class[exported] == "samplyr_error_prn_repeated_parent"
    ))
    expect_identical(sum(exported), 11L)
  }
})

test_that("every PRN method below every repeating parent is refused", {
  skip_if_not_installed("survey")
  frame <- prn_repeated_frame()
  reached <- character(0)
  for (parent in c("srswr", "pps_multinomial", "pps_chromy")) {
    for (method in c(
      "srswor",
      "bernoulli",
      "pps_poisson",
      "pps_sps",
      "pps_pareto"
    )) {
      s <- suppressMessages(
        execute(
          prn_repeated_design(method, parent),
          frame,
          seed = 3
        ),
        classes = "samplyr_message_prn_repeated_parent"
      )
      expect_error(
        as_svydesign(s),
        class = "samplyr_error_prn_repeated_parent"
      )
      reached <- c(reached, paste(parent, method))
    }
  }
  expect_length(unique(reached), 15L)

  # A parent drawn without replacement leaves each unit one separate draw.
  once <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  expect_no_message(
    s <- execute(once, frame, seed = 3),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_s3_class(as_svydesign(s), "survey.design")
})

test_that("a listing that gives each hit its own PRNs exports", {
  skip_if_not_installed("survey")
  psus <- data.frame(psu = 1:3, sz = c(1, 2, 3))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = sz) |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  first <- execute(design, psus, stages = 1, seed = 4)
  expect_true(anyDuplicated(first$psu) > 0L)
  listing <- do.call(
    rbind,
    lapply(seq_len(nrow(first)), function(r) {
      data.frame(
        psu = first$psu[r],
        .draw_1 = first$.draw_1[r],
        id = 1:4 + 10 * r,
        m = 1,
        u = (1:4) / 5 - r / 50,
        y = 1:4
      )
    })
  )
  expect_no_message(
    s <- execute(first, listing, seed = 5),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_s3_class(as_svydesign(s), "survey.design")
  expect_s3_class(as_svrepdesign(s, type = "fay_gen_rep"), "svyrep.design")
  expect_type(joint_expectation(s), "list")
  expect_false(any(
    variance_estimators(s)$class %in% "samplyr_error_prn_repeated_parent"
  ))

  # The same units listed once share their PRNs across the hits.
  once <- listing[listing$.draw_1 == first$.draw_1[1] | TRUE, ]
  once <- once[!duplicated(once$psu * 100 + once$id %% 10), ]
  once$.draw_1 <- NULL
  once$id <- once$psu * 100 + once$id %% 10
  expect_message(
    s <- execute(first, once, seed = 5),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_error(as_svydesign(s), class = "samplyr_error_prn_repeated_parent")
})

test_that("a replayed sample with PRNs reused across hits is refused", {
  skip_if_not_installed("survey")
  frame <- prn_repeated_frame()[1:4, ]
  s <- suppressMessages(
    execute(prn_repeated_design(), frame, seed = 2),
    classes = "samplyr_message_prn_repeated_parent"
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(s, path, frame = frame)
  replayed <- suppressMessages(
    replay_design(read_design(path), frame),
    classes = "samplyr_message_prn_repeated_parent"
  )
  expect_error(
    as_svydesign(replayed),
    class = "samplyr_error_prn_repeated_parent"
  )
})

# The rule is the definition of a copy: two hits of one unit that draw on
# equal PRNs select the same subsample. Each test asserts that its sample
# reaches that case before checking the error.
prn_routes_refused <- function(s) {
  routes <- character(0)
  expect_error(
    as_svydesign(s),
    class = "samplyr_error_prn_repeated_parent"
  )
  routes <- c(routes, "linearization")
  for (type in c("JKn", "bootstrap", "gen_boot", "fay_gen_rep")) {
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_prn_repeated_parent"
    )
    routes <- c(routes, type)
  }
  expect_error(
    joint_expectation(s),
    class = "samplyr_error_prn_repeated_parent"
  )
  report <- variance_estimators(s)
  exported <- !report$status %in% "not_applicable" &
    report$estimator != "Random groups"
  expect_true(all(
    report$class[exported] == "samplyr_error_prn_repeated_parent"
  ))
  c(routes, "joint", "report")
}

test_that("a per-hit listing whose hits share PRNs is refused", {
  skip_if_not_installed("survey")
  psus <- data.frame(psu = 1:3, sz = c(1, 2, 3))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_multinomial", mos = sz) |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  first <- execute(design, psus, stages = 1, seed = 4)
  twice <- first$psu[duplicated(first$psu)]
  expect_length(twice, 1L)
  # Each hit has separate rows, but the PRNs are the unit's, copied.
  listing <- do.call(
    rbind,
    lapply(seq_len(nrow(first)), function(r) {
      data.frame(
        psu = first$psu[r],
        .draw_1 = first$.draw_1[r],
        hh = 1:4,
        m = 1,
        u = c(0.11, 0.42, 0.63, 0.84) + first$psu[r] / 100,
        y = 1:4
      )
    })
  )
  expect_message(
    s <- execute(first, listing, seed = 5),
    class = "samplyr_message_prn_repeated_parent"
  )
  drawn <- split(s$hh[s$psu == twice], s$.draw_1[s$psu == twice])
  expect_length(drawn, 2L)
  expect_identical(drawn[[1]], drawn[[2]])
  expect_setequal(
    prn_routes_refused(s),
    c(
      "linearization",
      "JKn",
      "bootstrap",
      "gen_boot",
      "fay_gen_rep",
      "joint",
      "report"
    )
  )
})

test_that("a later phase is an error when an earlier one reuses PRNs", {
  skip_if_not_installed("survey")
  frame <- prn_repeated_frame()[1:4, ]
  first <- suppressMessages(
    execute(prn_repeated_design(), frame, seed = 2),
    classes = "samplyr_message_prn_repeated_parent"
  )
  expect_error(
    as_svydesign(first),
    class = "samplyr_error_prn_repeated_parent"
  )
  # The problem is phase 1's, said when phase 1 was drawn.
  expect_no_message(
    s <- execute(sampling_design() |> draw(frac = 0.5), first, seed = 1),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_true(nrow(s) > 0L)
  reached <- prn_routes_refused(s)
  expect_error(
    as_svydesign(s),
    "of phase 1",
    class = "samplyr_error_prn_repeated_parent"
  )
  report <- variance_estimators(
    sampling_design() |> draw(frac = 0.5),
    first
  )
  exported <- !report$status %in% "not_applicable" &
    report$estimator != "Random groups"
  expect_true(all(
    report$class[exported] == "samplyr_error_prn_repeated_parent"
  ))
  expect_setequal(
    reached,
    c(
      "linearization",
      "JKn",
      "bootstrap",
      "gen_boot",
      "fay_gen_rep",
      "joint",
      "report"
    )
  )
})

test_that("a later phase drawn on PRNs its parent's hits share is refused", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:6,
    u = c(0.05, 0.25, 0.4, 0.55, 0.7, 0.9),
    y = c(2, 4, 6, 8, 10, 12)
  )
  first <- execute(
    sampling_design() |> draw(n = 6, method = "srswr"),
    frame,
    seed = 1
  )
  expect_true(anyDuplicated(first$id) > 0L)
  second <- sampling_design() |> draw(frac = 0.5, method = "bernoulli", prn = u)
  expect_message(
    s <- execute(second, first, seed = 2),
    class = "samplyr_message_prn_repeated_parent"
  )
  # A unit hit twice is selected in both hits or in neither.
  hits <- table(first$id)
  repeated <- as.integer(names(hits)[hits > 1L])
  kept <- table(factor(s$id, levels = repeated))
  expect_true(all(kept %in% c(0L, hits[as.character(repeated)])))
  for (type in c("gen_boot", "fay_gen_rep")) {
    expect_error(
      as_svrepdesign(s, type = type, replicates = 10),
      class = "samplyr_error_prn_repeated_parent"
    )
  }
  report <- variance_estimators(second, first)
  expect_identical(
    report$class[report$estimator == "Generalized bootstrap"],
    "samplyr_error_prn_repeated_parent"
  )

  # PRNs of each hit's own clear it.
  own <- dplyr::mutate(first, v = (seq_len(6) - 0.5) / 6)
  expect_no_message(
    s <- execute(
      sampling_design() |> draw(frac = 0.5, method = "bernoulli", prn = v),
      own,
      seed = 2
    ),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_s3_class(
    as_svrepdesign(s, type = "gen_boot", replicates = 10),
    "svyrep.design"
  )
})

test_that("a third phase is checked against the hits of the first", {
  frame <- data.frame(
    id = 1:6,
    u = c(0.05, 0.25, 0.4, 0.55, 0.7, 0.9)
  )
  first <- execute(
    sampling_design() |> draw(n = 6, method = "srswr"),
    frame,
    seed = 1
  )
  expect_true(anyDuplicated(first$id) > 0L)
  second <- execute(
    sampling_design() |> draw(n = 6, method = "srswor"),
    first,
    seed = 2
  )
  third <- sampling_design() |> draw(frac = 0.5, method = "bernoulli", prn = u)
  expect_message(
    s <- execute(third, second, seed = 3),
    class = "samplyr_message_prn_repeated_parent"
  )
  found <- prn_repeated_parent_problem(s)
  expect_identical(c(found$phase, found$parent_phase), c(3L, 1L))
  expect_error(
    joint_expectation(s),
    class = "samplyr_error_prn_repeated_parent"
  )

  # PRNs of each hit's own clear it.
  own <- dplyr::mutate(second, v = (seq_len(6) - 0.5) / 6)
  expect_no_message(
    s <- execute(
      sampling_design() |> draw(frac = 0.5, method = "bernoulli", prn = v),
      own,
      seed = 3
    ),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_null(prn_repeated_parent_problem(s))
})

test_that("PRNs below a parent that cannot repeat a unit are accepted", {
  skip_if_not_installed("survey")
  # Rung 1: one draw per pool, and minimum replacement gives floor(E) or
  # ceiling(E) hits, so at most one when every expected hit E is at most one.
  frame <- data.frame(
    psu = rep(1:6, each = 4),
    ssu = rep(1:12, each = 2),
    sz = rep(c(1, 2, 3, 1, 2, 3), each = 4),
    u = (seq_len(24) - 0.5) / 24,
    m = 1,
    y = seq_len(24)
  )
  one_draw <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3) |>
      add_stage() |>
      cluster_by(ssu) |>
      draw(n = n, method = "pps_multinomial", mos = sz) |>
      add_stage() |>
      draw(n = 1, method = "pps_sps", mos = m, prn = u)
  }
  chromy <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = n, method = "pps_chromy", mos = sz) |>
      add_stage() |>
      draw(n = 2, method = "pps_sps", mos = m, prn = u)
  }
  by_allocation <- sampling_design() |>
    add_stage() |>
    stratify_by(half, alloc = "proportional") |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_multinomial", mos = sz) |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  srswr_twice <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "srswr") |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  by_certainty <- sampling_design() |>
    add_stage() |>
    stratify_by(half) |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_multinomial", mos = sz, certainty_size = 3) |>
    add_stage() |>
    draw(n = 2, method = "pps_sps", mos = m, prn = u)
  frame$half <- rep(1:2, each = 12)
  cases <- list(
    "one draw beside a certainty unit" = list(
      design = by_certainty,
      repeats = FALSE
    ),
    "one draw per pool" = list(design = one_draw(1), repeats = FALSE),
    "one draw per stratum by allocation" = list(
      design = by_allocation,
      repeats = FALSE
    ),
    "two draws per pool" = list(design = one_draw(2), repeats = TRUE),
    "chromy, hits at most one" = list(design = chromy(4), repeats = FALSE),
    "chromy, a unit expected 1.5 times" = list(
      design = chromy(6),
      repeats = TRUE
    )
  )
  reached <- character(0)
  for (case in names(cases)) {
    design <- cases[[case]]$design
    repeats <- cases[[case]]$repeats
    if (repeats) {
      expect_message(
        s <- execute(design, frame, seed = 1),
        class = "samplyr_message_prn_repeated_parent"
      )
      expect_error(
        as_svrepdesign(s, type = "fay_gen_rep"),
        class = "samplyr_error_prn_repeated_parent"
      )
    } else {
      expect_no_message(
        s <- execute(design, frame, seed = 1),
        class = "samplyr_message_prn_repeated_parent"
      )
      expect_s3_class(
        suppressWarnings(
          as_svydesign(s),
          classes = "samplyr_warning_lonely_psu"
        ),
        "survey.design"
      )
    }
    # The report agrees on the sample and on the design with its frame.
    for (report in list(
      variance_estimators(s),
      variance_estimators(design, frame)
    )) {
      expect_identical(
        "samplyr_error_prn_repeated_parent" %in% report$class,
        repeats,
        info = case
      )
    }
    reached <- c(reached, case)
  }
  expect_setequal(reached, names(cases))

  # Without a digest, the expected hits are unknown, so the stage is an error,
  # while a size of one draw still determines it.
  s <- suppressMessages(
    execute(
      chromy(4),
      frame,
      seed = 1,
      frame_digest = "none"
    ),
    classes = "samplyr_message_prn_repeated_parent"
  )
  expect_error(
    as_svrepdesign(s, type = "fay_gen_rep"),
    class = "samplyr_error_prn_repeated_parent"
  )
  s <- execute(one_draw(1), frame, seed = 1, frame_digest = "none")
  expect_s3_class(
    suppressWarnings(as_svydesign(s), classes = "samplyr_warning_lonely_psu"),
    "survey.design"
  )
  # Without a frame, the report lists the error as a risk, and the design
  # decides where it can.
  report <- variance_estimators(chromy(4))
  expect_false("samplyr_error_prn_repeated_parent" %in% report$class)
  expect_true(any(grepl(
    "samplyr_error_prn_repeated_parent",
    report$sample_risk,
    fixed = TRUE
  )))
  report <- variance_estimators(one_draw(1))
  expect_false(any(grepl(
    "samplyr_error_prn_repeated_parent",
    c(report$class, report$sample_risk),
    fixed = TRUE
  )))
  report <- variance_estimators(srswr_twice)
  expect_true("samplyr_error_prn_repeated_parent" %in% report$class)
})

test_that("PRNs at a stage that takes every unit are accepted", {
  skip_if_not_installed("survey")
  # Every hit has the whole subsample under any draw, so the copies add
  # no dependence.
  frame <- prn_repeated_frame()[1:4, ]
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "srswr") |>
    add_stage() |>
    draw(frac = 1, method = "bernoulli", prn = u)
  expect_no_message(
    s <- execute(design, frame, seed = 2),
    class = "samplyr_message_prn_repeated_parent"
  )
  expect_s3_class(
    as_svrepdesign(s, type = "rwyb", replicates = 20),
    "svyrep.design"
  )
  expect_false(
    "samplyr_error_prn_repeated_parent" %in% variance_estimators(s)$class
  )
  # The design report states it without a digest.
  s <- execute(design, frame, seed = 2, frame_digest = "none")
  expect_s3_class(
    as_svrepdesign(s, type = "rwyb", replicates = 20),
    "svyrep.design"
  )
  # A size that takes every unit shows only in the digest.
  whole <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "srswr") |>
    add_stage() |>
    draw(n = 4, method = "pps_sps", mos = m, prn = u)
  s <- execute(whole, frame, seed = 2)
  expect_s3_class(as_svydesign(s), "survey.design")
  s <- suppressMessages(
    execute(whole, frame, seed = 2, frame_digest = "none"),
    classes = "samplyr_message_prn_repeated_parent"
  )
  expect_error(
    as_svydesign(s),
    class = "samplyr_error_prn_repeated_parent"
  )
})

## Simple random sampling on permanent random numbers

# Oracle: the ids of the n rows with the smallest PRNs of each pool, ties
# going to the earlier row, written out with order().
smallest_ids <- function(frame, n, pool = rep(1L, nrow(frame))) {
  n <- rep_len(n, length(unique(pool)))
  names(n) <- unique(pool)
  unlist(
    lapply(split(seq_len(nrow(frame)), pool), function(rows) {
      k <- n[[as.character(pool[rows[1]])]]
      frame$id[rows[order(frame$u[rows])[seq_len(k)]]]
    }),
    use.names = FALSE
  )
}

srs_prn_frame <- function() {
  set.seed(11)
  data.frame(
    id = 1:60,
    psu = rep(1:12, each = 5),
    g = rep(c("a", "b", "c"), each = 20),
    x = 60:1,
    u = runif(60),
    y = rnorm(60, 50, 10)
  )
}

test_that("srswor on PRNs takes the smallest PRNs of each pool on every path", {
  frame <- srs_prn_frame()
  seen <- character(0)
  compact <- draw_srswor_compact
  by_group <- sample_srswor_by_group_indices
  generic <- draw_sample
  local_mocked_bindings(
    draw_srswor_compact = function(...) {
      seen <<- c(seen, "compact")
      compact(...)
    },
    sample_srswor_by_group_indices = function(...) {
      seen <<- c(seen, "by_group")
      by_group(...)
    },
    draw_sample = function(data, n, draw_spec, ...) {
      if (identical(draw_spec$method, "srswor")) {
        seen <<- c(seen, "generic")
      }
      generic(data, n, draw_spec, ...)
    }
  )
  path <- function(design, expected, oracle) {
    seen <<- character(0)
    s <- execute(design, frame, seed = 1)
    expect_identical(unique(seen), expected)
    expect_setequal(s$id, oracle)
    s
  }

  path(
    sampling_design() |> draw(n = 7, prn = u),
    "compact",
    smallest_ids(frame, 7)
  )
  path(
    sampling_design() |> stratify_by(g) |> draw(n = 4, prn = u),
    "by_group",
    smallest_ids(frame, 4, frame$g)
  )
  path(
    sampling_design() |>
      stratify_by(g) |>
      draw(n = c(a = 2, b = 5, c = 3), prn = u),
    "by_group",
    smallest_ids(frame, c(2, 5, 3), frame$g)
  )
  # The control order changes the rows' order, not their PRNs.
  path(
    sampling_design() |> draw(n = 7, control = x, prn = u),
    "generic",
    smallest_ids(frame, 7)
  )

  # A second stage drawn within each selected PSU.
  seen <- character(0)
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2, prn = u)
  s <- execute(two, frame, seed = 1)
  expect_true("by_group" %in% seen)
  drawn <- frame[frame$psu %in% s$psu, ]
  expect_setequal(s$id, smallest_ids(drawn, 2, drawn$psu))
})

test_that("tied PRNs at the boundary go to the earlier row", {
  frame <- data.frame(id = 1:5, u = c(0.5, 0.2, 0.5, 0.5, 0.1))
  s <- execute(sampling_design() |> draw(n = 3, prn = u), frame, seed = 1)
  expect_setequal(s$id, c(1L, 2L, 5L))
  s <- execute(sampling_design() |> draw(n = 4, prn = u), frame, seed = 1)
  expect_setequal(s$id, c(1L, 2L, 3L, 5L))
})

test_that("srswor on the same PRNs is nested in the size and ignores the seed", {
  frame <- srs_prn_frame()
  design <- function(n) {
    sampling_design() |> stratify_by(g) |> draw(n = n, prn = u)
  }
  small <- execute(design(3), frame, seed = 1)
  large <- execute(design(8), frame, seed = 2)
  expect_true(all(small$id %in% large$id))
  expect_setequal(execute(design(3), frame, seed = 99)$id, small$id)
  frac <- execute(
    sampling_design() |> stratify_by(g) |> draw(frac = 0.4, prn = u),
    frame,
    seed = 3
  )
  expect_true(all(small$id %in% frac$id))

  # Reversed PRNs keep two samples disjoint when their sizes fit in the pool.
  reversed <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 10, prn = v),
    transform(frame, v = 1 - u),
    seed = 1
  )
  expect_length(intersect(reversed$id, large$id), 0L)
})

test_that("a reserve on PRNs releases in PRN order", {
  frame <- srs_prn_frame()
  plain <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 3, prn = u),
    frame,
    seed = 1
  )
  listed <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 3, reserve = 4, prn = u),
    frame,
    seed = 2
  )
  expect_setequal(listed$id[listed$.reserve_1 == 0L], plain$id)
  for (h in c("a", "b", "c")) {
    pool <- frame[frame$g == h, ]
    order_ids <- pool$id[order(pool$u)][1:7]
    rows <- listed[listed$g == h, ]
    expect_identical(
      rows$.reserve_1[match(order_ids, rows$id)],
      c(0L, 0L, 0L, 1:4)
    )
  }

  # Tied PRNs across the main sample and the reserve go earlier row first.
  tied <- data.frame(id = 1:6, u = c(0.3, 0.1, 0.3, 0.9, 0.3, 0.8))
  s <- execute(
    sampling_design() |> draw(n = 2, reserve = 2, prn = u),
    tied,
    seed = 1
  )
  expect_identical(
    s$.reserve_1[match(c(2L, 1L, 3L, 5L), s$id)],
    c(0L, 0L, 1L, 2L)
  )
})

test_that("srswor on PRNs exports as a simple random sample", {
  skip_if_not_installed("survey")
  frame <- srs_prn_frame()
  s <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 6, prn = u),
    frame,
    seed = 1
  )
  hand <- sum(vapply(
    c("a", "b", "c"),
    function(h) 20^2 * (1 - 6 / 20) * stats::var(s$y[s$g == h]) / 6,
    numeric(1)
  ))
  est <- survey::svytotal(~y, as_svydesign(s))
  expect_equal(as.numeric(survey::SE(est))^2, hand)
})

test_that("a PRN srswor phase 2 within phase 1's pools is exported as one phase", {
  skip_if_not_installed("survey")
  frame <- srs_prn_frame()
  phase1 <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 12),
    frame,
    seed = 1
  )
  phase1$v <- stats::runif(nrow(phase1))
  phase2 <- execute(
    sampling_design() |> stratify_by(g) |> draw(n = 5, prn = v),
    phase1,
    seed = 2
  )
  for (h in c("a", "b", "c")) {
    pool <- phase1[phase1$g == h, ]
    expect_setequal(phase2$id[phase2$g == h], pool$id[order(pool$v)][1:5])
  }
  d <- as_svydesign(phase2)
  expect_s3_class(d, "survey.design2")
  hand <- sum(vapply(
    c("a", "b", "c"),
    function(h) 20^2 * (1 - 5 / 20) * stats::var(phase2$y[phase2$g == h]) / 5,
    numeric(1)
  ))
  expect_equal(as.numeric(survey::SE(survey::svytotal(~y, d)))^2, hand)
})

test_that("srswor shares the PRN guards of the other PRN methods", {
  frame <- srs_prn_frame()
  frame$upsu <- stats::runif(12)[frame$psu]
  shared <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, prn = upsu) |>
    add_stage() |>
    draw(n = 2, prn = upsu)
  expect_error(
    execute(shared, frame, seed = 1),
    class = "samplyr_error_prn_shared"
  )
  # A stage that takes every PSU draws nothing on its PRNs.
  census <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1, prn = upsu) |>
    add_stage() |>
    draw(n = 2, prn = upsu)
  expect_no_error(execute(census, frame, seed = 1))
  expect_error(
    execute(sampling_design() |> draw(n = 5, prn = u), frame, reps = 2),
    class = "samplyr_error_execute_argument"
  )
})

test_that("srswor does not accept PRNs when the installed sondage cannot use them", {
  local_mocked_bindings(sondage_srs_takes_prn = function() FALSE)
  expect_error(
    sampling_design() |> draw(n = 5, prn = u),
    "requires a version of sondage",
    class = "samplyr_error_draw_method_argument"
  )
  expect_no_error(sampling_design() |> draw(n = 5))
})
