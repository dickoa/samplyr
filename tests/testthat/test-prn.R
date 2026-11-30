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
      draw(n = 10, method = "srswor", prn = u),
    "prn.*only supported"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, prn = u),
    "prn.*only supported"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_cps", mos = size, prn = u),
    "prn.*only supported"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_multinomial", mos = size, prn = u),
    "prn.*only supported"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_chromy", mos = size, prn = u),
    "prn.*only supported"
  )
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_systematic_mr", mos = size, prn = u),
    "prn.*only supported"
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
    "NA"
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
    "\\(0, 1\\)"
  )
  expect_error(
    sampling_design() |>
      draw(n = 5, method = "pps_sps", mos = size, prn = u) |>
      execute(frame_high, seed = 1),
    "\\(0, 1\\)"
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
    "numeric"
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
    class = "samplyr_error_frame_missing_vars"
  )
  expect_error(validate_frame(design, frame_no_prn), "PRN")

  # Non-numeric PRN
  frame_char_prn <- data.frame(id = 1:10, size = 10:19, u = letters[1:10])
  expect_error(validate_frame(design, frame_char_prn), "numeric")

  # PRN with NAs
  frame_na_prn <- data.frame(id = 1:10, size = 10:19, u = c(runif(9), NA))
  expect_error(validate_frame(design, frame_na_prn), "NA")

  # PRN out of range
  frame_bad_prn <- data.frame(
    id = 1:10,
    size = 10:19,
    u = seq(0, 0.9, length.out = 10)
  )
  expect_error(validate_frame(design, frame_bad_prn), "\\(0, 1\\)")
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

test_that("a stage reusing the PRNs of a stage above is refused on every route", {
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
  # A listing that carries the stage 1 PRN of its unit.
  listing <- data.frame(psu = first$psu, id = first$id, u = first$u)
  refused(execute(first, listing, seed = 2))

  # A copy in a register of its own.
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
    "stage 3 selects on the permanent random numbers stage 1 drew on",
    fixed = TRUE
  )
})

test_that("stages with PRNs of their own multiply their chances", {
  # Oracle: enumeration of the four equally likely PRN pairs of one unit,
  # one value below the rate and one above at each stage.
  design <- two_stage_bernoulli(u, v)
  grid <- expand.grid(u = c(0.2, 0.7), v = c(0.3, 0.8))
  selected <- vapply(
    seq_len(nrow(grid)),
    function(i) {
      frame <- data.frame(id = 1L, psu = 1L, u = grid$u[[i]], v = grid$v[[i]])
      nrow(suppressWarnings(execute(design, frame, seed = 1)))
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
      "x: stage 2 selects on the permanent random numbers stage 1 drew on",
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
  # Stage 2's register drops u, and stage 3's copies stage 1's. A unit then
  # passes both thresholds whenever its u is below 1/2, a chance of 1/2,
  # and the product of the stages would weight it 4 rather than 2.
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

  # Stage 2's register holds a u stage 2 never drew on, and stage 3's copies
  # it. Stage 3 is then independent of stage 1. Oracle: closed form, unit 1
  # has 1/2 at stage 1 and 1/2 at stage 3.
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
    "w holds, on 1 row, the value of u the row's unit was selected on",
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

  # A unit drawn with certainty is taken whatever its PRN, so a later stage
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
  first <- suppressWarnings(execute(design, sized, stages = 1, seed = 1))
  expect_identical(sort(first$id), c(1L, 4L))
  expect_identical(first$.weight[first$id == 4L], 1)
  certain <- data.frame(psu = 4L, id = 4L, u = 0.8)
  expect_no_error(suppressWarnings(execute(first, certain, seed = 2)))
  # Every route that draws nothing reads the same certainty unit, whose w
  # alone copies its u.
  sized$w <- c(0.11, 0.21, 0.31, 0.8)
  design$stages[[2]]$draw_spec$prn <- "w"
  expect_true(validate_frame(design, sized))
  expect_equal(
    exante_expectation(design, sized, key = id)$expectation,
    c(rep(2 / 53 * 0.5, 3), 0.5)
  )
  expect_no_error(suppressWarnings(execute(design, sized, seed = 1)))
  drawn <- data.frame(psu = c(1L, 4L), id = c(1L, 4L), u = c(0.01, 0.8))
  expect_error(
    suppressWarnings(execute(first, drawn, seed = 2)),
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
  # The listing gives each hit of the unit its own row and PRN.
  ssus <- data.frame(psu = 1L, ssu = 1L, u = c(0.1, 0.2), .draw_1 = 1:2)
  middle <- execute(first, ssus, stages = 2, seed = 2)
  # Each hit's unit holds the other hit's value, not its own.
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

test_that("a replicated stage carries the PRN record of the stages above", {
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
  # A sample made before the record existed holds none.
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

test_that("the guard reads any cluster id and leaves a PRN's type to the draw", {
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
  # Oracle: closed form, 1/4 in phase 1 and 1/2 on PRNs of its own.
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
  # The record holds the last stage's values, whatever the column says now.
  renamed <- dplyr::mutate(first, copy = u, u = seq(0.11, 0.19, by = 0.02))
  refused(sampling_design() |> bern(copy), renamed)
  # Rows in another order keep their own values.
  refused(on_u, first[5:1, ])
  # A phase that takes every row stands between the two that share u.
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
  # Oracle: closed form, 1/2 at each of three phases on PRNs of their own.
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
  # Unit 1 has size zero at stage 2, and its row holds its PSU's PRN.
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
    # The same tie on a row a selection can reach is refused.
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

test_that("a listing apart from a phase is matched through its clusters", {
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
  # Each household's rows hold the value the other household was drawn on.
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
  # A cluster of several phase rows stands for the values of all of them.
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
